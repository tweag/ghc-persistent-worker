{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}

-- | Predict which interface files are needed to recompile a module @M@ from
-- @M@'s 'ModIface'.
--
-- The interface file of a module D is considered needed by a compilation of M
-- if:
-- * case 1: D is mentioned in the usages of the interface file (not merely
--   imported), or
-- * case 2: D's object file is mentioned with addDependentFile in the usages of
--   the interface file, or
-- * case 3: D is mentioned in the types of entities that are needed, those
--   types become needed entities too, or
-- * case 4: D is mentioned in the instances in scope of any class mentioned by
--   the types or the contexts of needed entities, the head and context of these
--   instances become needed entities too, or
-- * case 5: D is mentioned in the exports of the interface file, or
-- * case 6: the module D defines an orphan class instance or type family
--   instance or a RULES pragma, and M imports D transitively (perhaps this case
--   can be eliminated, but GHC loads eagerly interface files with orphan
--   instances and type families), or
-- * case 7: the module D defines a rules pragma that mentions in the left-hand
--   side a definition in the usages of M, or
-- * case 8: a definition from module D is mentioned in the unfolding of a
--   definition in M.
--
-- The module set is computed from the references recorded directly in @M@'s
-- interface plus the interfaces of every module so reached (via 'LoadIface'):
--
--   * case 1 (usages)        — @mi_usages@
--   * case 2 (object files)  — @UsageFile@, returned separately by 'neededFiles'
--   * case 3 (types)         — 'freeNamesIfDecl' minus its unfoldings
--   * case 4 (instances)     — @mi_insts@ classes and head tycons
--   * case 5 (exports)       — @mi_exports@
--   * case 6 (orphan insts)  — @dep_orphs@
--   * case 7 (orphan rules)  — @dep_orphs@, cross-referenced against the rules
--   * case 8 (unfoldings)    — 'freeNamesIfDecl' restricted to unfoldings
--
-- Known limitation: object files (case 2) are recorded as paths, not modules,
-- so they are reported by 'neededFiles' and cannot appear in the module-keyed
-- reason map.
--
module Internal.Compile.NeededIface
  ( NeededReason (..)
  , LoadIface
  , neededMods
  , neededFiles
  ) where

import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (maybeToList)
import qualified Data.Set as Set
import Data.Set (Set)
import GHC (ModuleName)
import GHC.Core (isOrphan)
import GHC.Data.FastString (unpackFS)
import GHC.Iface.Syntax (
  IfaceClsInst (..),
  IfaceDecl (..),
  IfaceFamInst (..),
  IfaceInfoItem (..),
  IfaceRule (..),
  freeNamesIfDecl,
  freeNamesIfRule,
  )
#if __GLASGOW_HASKELL__ < 914
import GHC.Iface.Syntax (IfaceDeclBoxed (..))
#endif
import GHC.Iface.Type (IfaceTyCon (..))
import GHC.Types.Avail (availNames)
import GHC.Types.Name (Name, nameModule_maybe, nameOccName)
import GHC.Types.Name.Occurrence (OccName, occNameString)
import GHC.Types.Name.Set (minusNameSet, nameSetElemsStable)
import GHC.Unit (Definite (..), GenUnit (..), Module, UnitId, mkModule, moduleName, moduleUnitId)
import GHC.Unit.Module.Deps (Usage (..), dep_orphs)
import GHC.Unit.Module.ModIface (
  ModIface,
  mi_decls,
  mi_deps,
  mi_exports,
  mi_fam_insts,
  mi_insts,
  mi_module,
  mi_rules,
  mi_usages,
  )

-- | Load the interface of a module, for following the closure.
--
-- Returning 'Nothing' means the interface is unavailable (e.g. an external
-- package module, or a missing file). The module is still reported as needed.
type LoadIface = Module -> IO (Maybe ModIface)

-- | Why a module is considered needed. One constructor per case of the
-- requirement, plus generic fallbacks for the two closures GHC loads eagerly.
--
-- Payloads are 'String' so the type stays free of GHC's @OccName@/@Name@
-- (which have no 'Show' instance).
data NeededReason
  = -- | case 1: mentioned in @mi_usages@
    UsedByUsages
  | -- | case 3: mentioned in a declaration's type
    MentionedInType String
  | -- | case 4: class or head of an instance in scope
    InstanceInScope String
  | -- | case 5: mentioned in the exports
    MentionedInExports
  | -- | case 6 fallback: module is in @dep_orphs@ and loaded eagerly
    OrphanModule
  | -- | case 7: orphan rule whose LHS mentions a used definition
    RuleMentionsUsedDefinition String
  | -- | case 8: mentioned in a declaration's unfolding
    MentionedInUnfolding String
  deriving stock (Eq, Ord, Show)

type Key = (UnitId, ModuleName)

usagesOf :: ModIface -> [Usage]
#if __GLASGOW_HASKELL__ >= 914
usagesOf iface =
  case mi_usages iface of
    Nothing -> []
    Just usages -> usages
#else
usagesOf = mi_usages
#endif

-- | The declarations of an interface, across the 9.10 ('IfaceDeclBoxed') and
-- 9.14 (@(Fingerprint, IfaceDecl)@) representations.
declsOf :: ModIface -> [IfaceDecl]
#if __GLASGOW_HASKELL__ >= 914
declsOf iface = map snd (mi_decls iface)
#else
declsOf iface = map ifBoxedDecl (mi_decls iface)
#endif

keyOfModule :: Module -> Key
keyOfModule m = (moduleUnitId m, moduleName m)

mkHomeModule :: UnitId -> ModuleName -> Module
mkHomeModule uid name = mkModule (RealUnit (Definite uid)) name

-- ---------------------------------------------------------------------------
-- Case 2: object files
-- ---------------------------------------------------------------------------

-- | Object files recorded in the usages (case 2), as paths.
neededFiles :: ModIface -> [FilePath]
neededFiles iface =
  [ unpackFS path
  | usage <- usagesOf iface
  , UsageFile { usg_file_path = path } <- [usage]
  ]

-- | References recorded directly in @iface@'s own interface fields.
selfRefs :: ModIface -> [(Module, NeededReason)]
selfRefs iface =
  usageRefs ++ exportRefs ++ orphanRefs ++ declRefs iface ++ instRefs iface
  where
    usageRefs =
      [ (m, UsedByUsages)
      | usage <- usagesOf iface
      , m <- usageModule usage
      ]
    usageModule = \case
      UsagePackageModule { usg_mod } -> [usg_mod]
      UsageHomeModule { usg_unit_id, usg_mod_name } ->
        [mkHomeModule usg_unit_id usg_mod_name]
      UsageHomeModuleInterface { usg_unit_id, usg_mod_name } ->
        [mkHomeModule usg_unit_id usg_mod_name]
      UsageMergedRequirement { usg_mod } -> [usg_mod]
      UsageFile {} -> []

    exportRefs =
      [ (m, MentionedInExports)
      | avail <- mi_exports iface
      , name <- availNames avail
      , m <- maybeToList (nameModule_maybe name)
      ]

    orphanRefs = [(m, OrphanModule) | m <- dep_orphs (mi_deps iface)]

-- | Modules mentioned in the declarations' types and, separately, unfoldings.
--
-- The two are separated by re-running 'freeNamesIfDecl' with the unfolding
-- items removed: the difference is exactly the names contributed by unfoldings.
--
-- References to the interface's own module are dropped: a module never needs
-- itself. Without this, every module's generated @$trModule@ \/ @$trModule1@
-- \/ ... bindings (the @Typeable@ representation) show up as unfolding reasons
-- for the module itself, because those bindings are mutually recursive.
declRefs :: ModIface -> [(Module, NeededReason)]
declRefs iface = concatMap refsFor (declsOf iface)
  where
    owner = keyOfModule (mi_module iface)

    refsFor decl =
      let label = declLabel decl
          allNames = freeNamesIfDecl decl
          nonUnfoldNames = freeNamesIfDecl (withoutUnfoldings decl)
          unfoldNames = allNames `minusNameSet` nonUnfoldNames
      in typeRefs label nonUnfoldNames ++ unfoldRefs label unfoldNames

    typeRefs label names =
      [ (m, MentionedInType label)
      | name <- nameSetElemsStable names
      , Just m <- [nameModule_maybe name]
      , keyOfModule m /= owner
      ]

    unfoldRefs label names =
      [ (m, MentionedInUnfolding label)
      | name <- nameSetElemsStable names
      , Just m <- [nameModule_maybe name]
      , keyOfModule m /= owner
      ]

declLabel :: IfaceDecl -> String
declLabel decl = occNameString (nameOccName (ifName decl))

-- | Drop the @HsUnfold@ items from an identifier declaration, leaving the rest
-- of the free names (type, record-selector details, arity, ...).
withoutUnfoldings :: IfaceDecl -> IfaceDecl
withoutUnfoldings decl@IfaceId { ifIdInfo = info } =
  decl { ifIdInfo = filter (not . isUnfoldItem) info }
withoutUnfoldings decl = decl

isUnfoldItem :: IfaceInfoItem -> Bool
isUnfoldItem (HsUnfold _ _) = True
isUnfoldItem _ = False

-- | Modules mentioned by the classes and head types of the instances.
--
-- The instance context is not stored in 'IfaceClsInst'; it lives on the dfun
-- declaration, which 'declRefs' already scans.
instRefs :: ModIface -> [(Module, NeededReason)]
instRefs iface =
  [ (m, InstanceInScope (occNameString (nameOccName (ifInstCls inst))))
  | inst <- mi_insts iface
  , name <- ifInstCls inst : ifDFun inst : tyConNames inst
  , m <- maybeToList (nameModule_maybe name)
  ]
  where
    tyConNames inst =
      [ ifaceTyConName tc
      | Just tc <- ifInstTys inst
      ]

-- | What @M@ contributes to the /precise/ reasons of an orphan or
-- family-instance module.
data RootInfo = RootInfo
  { rootClasses :: Set Name
  -- ^ classes @M@ instantiates (@ifInstCls@ of @mi_insts@)
  , rootFamilies :: Set Name
  -- ^ families @M@ instantiates (@ifFamInstFam@ of @mi_fam_insts@)
  , rootUsed :: Set (Module, OccName)
  -- ^ entities @M@ uses, from @usg_entities@ of the home-module usages
  }

rootInfo :: ModIface -> RootInfo
rootInfo iface =
  RootInfo
    { rootClasses = Set.fromList [ifInstCls inst | inst <- mi_insts iface]
    , rootFamilies = Set.fromList [ifFamInstFam fi | fi <- mi_fam_insts iface]
    , rootUsed =
        Set.fromList
          [ (mkHomeModule uid mn, occ)
          | usage <- usagesOf iface
          , UsageHomeModule { usg_unit_id = uid, usg_mod_name = mn, usg_entities = entities } <- [usage]
          , (occ, _) <- entities
          ]
    }

-- | Add the precise reasons that a loaded orphan/family-instance interface
-- supports. The generic fallback reason is kept: the module is still loaded
-- eagerly as an orphan/family-instance module even when it does not match the
-- narrower condition.
neededByRules :: RootInfo -> ModIface -> [NeededReason]
neededByRules info iface =
    [ RuleMentionsUsedDefinition (unpackFS (ifRuleName rule))
    | rule <- mi_rules iface
    , mentionsUsedDefinition rule
    ]
  where
    mentionsUsedDefinition rule =
      any isUsed (nameSetElemsStable (freeNamesIfRule rule))

    isUsed name =
      case nameModule_maybe name of
        Nothing -> False
        Just m -> (m, nameOccName name) `Set.member` info.rootUsed

-- ---------------------------------------------------------------------------
-- Entry points
-- ---------------------------------------------------------------------------

-- | Predict the needed modules, following the interface closure with @load@.
neededMods :: LoadIface -> ModIface -> IO (Map (UnitId, ModuleName) [NeededReason])
neededMods load root = go Map.empty Map.empty Set.empty (selfRefs root)
  where
    rootKey = keyOfModule (mi_module root)
    info = rootInfo root

    -- @go acc cache expanded refs@ computes the needed modules and reasons
    --
    -- * @acc@ reasons encountered so far
    -- * @cache@ loaded interfaces so far
    -- * @expanded@ modules whose references have been expanded
    -- * @refs@ references to analyse next
    --
    go acc _ _ [] = pure acc
    go acc cache expanded ((m, reason) : rest)
      | key == rootKey = go acc cache expanded rest
      | otherwise = do
          (cache', mIface) <- getIface load cache key m
          case mIface of
            Nothing ->
              go
                (insertReasons key [reason] acc)
                cache'
                expanded
                rest
            Just iface -> do
              case reason of
                -- rules only show up in modules that are listed in dep_orphs
                OrphanModule ->
                  go
                    (insertReasons key (reason : neededByRules info iface) acc)
                    cache'
                    expanded
                    rest
                _
                  | key `Set.member` expanded ->
                      go
                        (insertReasons key [reason] acc)
                        cache'
                        expanded
                        rest
                  | otherwise -> do
                      go
                        (insertReasons key [reason] acc)
                        cache'
                        (Set.insert key expanded)
                        -- References from a loaded interface: declaration
                        -- types/unfoldings (cases 3 and 8) and instance
                        -- classes/heads (case 4).
                        (declRefs iface ++ instRefs iface ++ rest)
      where
        key = keyOfModule m

        reasonsFor key acc = Map.findWithDefault [] key acc

getIface :: LoadIface -> Map Key (Maybe ModIface) -> Key -> Module -> IO (Map Key (Maybe ModIface), Maybe ModIface)
getIface load cache key m =
  case Map.lookup key cache of
    Just iface -> pure (cache, iface)
    Nothing -> do
      iface <- load m
      pure (Map.insert key iface cache, iface)

insertReasons
  :: Key -> [NeededReason] -> Map Key [NeededReason] -> Map Key [NeededReason]
insertReasons key reasons =
    Map.insertWith (\new old -> nub (new ++ old)) key reasons
