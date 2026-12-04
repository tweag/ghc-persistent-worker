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
--   * case 5 (exports)       — @mi_exports@ seem to be included in mi_usages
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
import GHC.Types.Name.Set (NameSet, minusNameSet, nameSetElemsStable)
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

-- | References to modules and other entities
--
data Reference
  = -- | A module reference with a reason
    ModuleRef Module NeededReason
  | -- | An entity reference
    EntityRef Module OccName

-- | References recorded directly in @iface@'s own interface fields.
selfRefs :: ModIface -> [Reference]
selfRefs iface =
  usageRefs ++ orphanRefs ++ declRefs iface ++ instRefs iface ++ usedEntityRefs iface
  where
    usageRefs =
      [ ModuleRef m UsedByUsages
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

    orphanRefs = [ModuleRef m OrphanModule | m <- dep_orphs (mi_deps iface)]

-- | The entities @M@ actually uses, from @usg_entities@. The closure follows
-- the types and unfoldings of these, and of nothing else: walking every
-- declaration of every loaded interface would attribute references from
-- definitions M never uses.
usedEntityRefs :: ModIface -> [Reference]
usedEntityRefs iface =
  [ EntityRef (mkHomeModule uid mn) occ
  | usage <- usagesOf iface
  , UsageHomeModule { usg_unit_id = uid, usg_mod_name = mn, usg_entities = entities } <- [usage]
  , (occ, _) <- entities
  ]

-- | Modules mentioned in the declarations' types and, separately, unfoldings.
--
-- The two are separated by re-running 'freeNamesIfDecl' with the unfolding
-- items removed: the difference is exactly the names contributed by unfoldings.
--
-- References to the interface's own module are dropped: a module never needs
-- itself. Without this, every module's generated @$trModule@ \/ @$trModule1@
-- \/ ... bindings (the @Typeable@ representation) show up as unfolding reasons
-- for the module itself, because those bindings are mutually recursive.
--
-- Each referenced name yields both a module reference (so the module is
-- recorded) and an entity reference (so the declaration can be walked if that
-- entity is needed). Compiler-generated names only yield the module reference.
declRefs :: ModIface -> [Reference]
declRefs iface = concatMap (declWork iface) (declsOf iface)

-- | The references made by one declaration.
declWork :: ModIface -> IfaceDecl -> [Reference]
declWork iface decl = typeWork ++ unfoldWork
  where
    owner = keyOfModule (mi_module iface)
    label = declLabel decl
    allNames = freeNamesIfDecl decl
    nonUnfoldNames = freeNamesIfDecl (withoutUnfoldings decl)
    unfoldNames = allNames `minusNameSet` nonUnfoldNames

    typeWork = nameWork owner (MentionedInType label) nonUnfoldNames
    unfoldWork = nameWork owner (MentionedInUnfolding label) unfoldNames

-- | A module reference plus an entity reference for each name, skipping the
-- referencing module itself and compiler-generated definitions.
nameWork :: Key -> NeededReason -> NameSet -> [Reference]
nameWork owner reason names =
  concat
    [ ModuleRef m reason : entityWork name m
    | name <- nameSetElemsStable names
    , Just m <- [nameModule_maybe name]
    , keyOfModule m /= owner
    ]
  where
    entityWork name m
      | isGeneratedName name = []
      | otherwise = [EntityRef m (nameOccName name)]

-- | A declaration whose occurrence is compiler-generated (@$f...@ dfuns,
-- @$tc...@ reps, @$trModule@, ...), never a user definition.
isGeneratedName :: Name -> Bool
isGeneratedName name =
  case occNameString (nameOccName name) of
    ('$' : _) -> True
    _ -> False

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
-- declaration, so the dfun is an entity reference (walking it yields the
-- context's types).
instRefs :: ModIface -> [Reference]
instRefs iface = classRefs ++ headRefs
  where
    classRefs =
      [ ModuleRef m (InstanceInScope (occNameString (nameOccName (ifInstCls inst))))
      | inst <- mi_insts iface
      , name <- ifInstCls inst : ifDFun inst : tyConNames inst
      , Just m <- [nameModule_maybe name]
      ]

    headRefs =
      [ EntityRef m (nameOccName name)
      | inst <- mi_insts iface
      , name <- ifInstCls inst : ifDFun inst : tyConNames inst
      , Just m <- [nameModule_maybe name]
      ]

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
neededMods load root = go Map.empty Map.empty Set.empty Set.empty (selfRefs root)
  where
    rootKey = keyOfModule (mi_module root)
    info = rootInfo root

    -- @go acc cache expanded walked work@ computes the needed modules and
    -- reasons.
    --
    -- * @acc@ reasons encountered so far
    -- * @cache@ loaded interfaces so far
    -- * @expanded@ modules whose instances have been scanned
    -- * @walked@ entities whose declarations have been walked
    -- * @work@ references to analyse next
    --
    go acc _ _ _ [] = pure acc
    go acc cache expanded walked (work : rest) =
      case work of
        ModuleRef m reason -> stepModule acc cache expanded walked m reason rest
        EntityRef m occ -> stepEntity acc cache expanded walked m occ rest

    -- A module reference: record it, scan its instances once, and (for an
    -- orphan module) look for rules. Its declarations are not walked here.
    stepModule acc cache expanded walked m reason rest
      | key == rootKey = go acc cache expanded walked rest
      | otherwise = do
          (cache', mIface) <- getIface load cache key m
          let acc' = insertReasons key [reason] acc
          case mIface of
            Nothing -> go acc' cache' expanded walked rest
            Just iface
              | key `Set.member` expanded ->
                  go acc' cache' expanded walked rest
              | otherwise ->
                  case reason of
                    -- rules only show up in modules listed in dep_orphs
                    OrphanModule ->
                      go
                        (insertReasons key (neededByRules info iface) acc')
                        cache'
                        (Set.insert key expanded)
                        walked
                        rest
                    _ ->
                      go
                        acc'
                        cache'
                        (Set.insert key expanded)
                        walked
                        (instRefs iface ++ rest)
      where
        key = keyOfModule m

    -- A needed entity: walk that declaration's type (case 3) and unfolding
    -- (case 8). This is what keeps the closure from following declarations M
    -- does not use.
    stepEntity acc cache expanded walked m occ rest
      | key == rootKey = go acc cache expanded walked rest
      | ent `Set.member` walked = go acc cache expanded walked rest
      | otherwise = do
          (cache', mIface) <- getIface load cache key m
          let walked' = Set.insert ent walked
          case mIface of
            Nothing -> go acc cache' expanded walked' rest
            Just iface ->
              case Map.lookup occ (declMap iface) of
                Nothing -> go acc cache' expanded walked' rest
                Just decl -> go acc cache' expanded walked' (declWork iface decl ++ rest)
      where
        key = keyOfModule m
        ent = (key, occ)


declMap :: ModIface -> Map OccName IfaceDecl
declMap iface =
  Map.fromList
    [ (nameOccName (ifName decl), decl)
    | decl <- declsOf iface
    ]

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
