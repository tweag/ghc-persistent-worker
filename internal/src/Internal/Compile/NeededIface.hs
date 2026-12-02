{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}

-- | Predict which interface files are needed to recompile a module @M@ from
-- @M@'s 'ModIface'.
--
-- This follows the design in @DESIGN_min_iface.md@. It has two layers:
--
--   1. a /closure/ over module references, which decides the module set;
--   2. a /reason/ attribution, which explains every module in that set with the
--      case of the requirement that pulled it in.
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
--   * case 7 (family insts)  — @dep_finsts@
--   * case 8 (orphan rules)  — @dep_orphs@, cross-referenced against the rules
--   * case 9 (unfoldings)    — 'freeNamesIfDecl' restricted to unfoldings
--
-- Cases 6 and 7 use the transitive closures @dep_orphs@/@dep_finsts@, which
-- GHC loads eagerly; those closures are slightly wider than the requirement's
-- wording, so a module in them that does not match the precise condition is
-- still reported, with the generic @OrphanModule@/@FamilyInstanceModule@ reason.
--
-- Known limitation: object files (case 2) are recorded as paths, not modules,
-- so they are reported by 'neededFiles' and cannot appear in the module-keyed
-- reason map.
module Internal.Compile.NeededIface
  ( NeededReason (..)
  , LoadIface
  , NeedResult (..)
  , neededMods
  , neededModuleList
  , neededFiles
  , neededModsWithReasons
  ) where

import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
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
import GHC.Unit.Module.Deps (Usage (..), dep_finsts, dep_orphs)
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
  | -- | case 6: orphan instance of a class @M@ also instantiates
    OrphanInstanceOfClass String
  | -- | case 6/8 fallback: module is in @dep_orphs@ and loaded eagerly
    OrphanModule
  | -- | case 7: family instance for a family @M@ also instantiates
    FamilyInstanceForFamily String
  | -- | case 7 fallback: module is in @dep_finsts@
    FamilyInstanceModule
  | -- | case 8: orphan rule whose LHS mentions a used definition
    RuleMentionsUsedDefinition String
  | -- | case 9: mentioned in a declaration's unfolding
    MentionedInUnfolding String
  deriving stock (Eq, Ord, Show)

-- | The full prediction, keeping module references and file references apart
-- because an object file cannot be represented as a module.
data NeedResult = NeedResult
  { nrModules :: Map (UnitId, ModuleName) [NeededReason]
  , nrFiles :: [FilePath]
  }
  deriving stock (Eq)

type Key = (UnitId, ModuleName)

-- | Whether a reference's interface should have its declarations walked.
data Walk
  = -- | Read the interface and follow its declaration types/unfoldings and
    -- instances (cases 3, 4 and 9).
    Expand
  | -- | Read the interface only to attribute a precise reason; do not follow
    -- its declarations. Used for @dep_orphs@/@dep_finsts@, whose head types
    -- GHC does not force.
    Inspect
  deriving stock (Eq)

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

maybeToList :: Maybe a -> [a]
maybeToList Nothing = []
maybeToList (Just a) = [a]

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

-- ---------------------------------------------------------------------------
-- Phase 1: the module set
-- ---------------------------------------------------------------------------

-- | References recorded directly in @iface@'s own interface fields.
selfRefs :: ModIface -> [(Module, NeededReason, Walk)]
selfRefs iface =
  usageRefs ++ exportRefs ++ orphanRefs ++ finstRefs ++ declRefs iface ++ instRefs iface
  where
    usageRefs =
      [ (m, UsedByUsages, Expand)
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
      [ (m, MentionedInExports, Expand)
      | avail <- mi_exports iface
      , name <- availNames avail
      , m <- maybeToList (nameModule_maybe name)
      ]

    orphanRefs = [(m, OrphanModule, Inspect) | m <- dep_orphs (mi_deps iface)]
    finstRefs = [(m, FamilyInstanceModule, Inspect) | m <- dep_finsts (mi_deps iface)]

-- | References from a loaded interface: declaration types/unfoldings (cases 3
-- and 9) and instance classes/heads (case 4).
closureRefs :: ModIface -> [(Module, NeededReason, Walk)]
closureRefs iface = declRefs iface ++ instRefs iface

-- | Modules mentioned in the declarations' types and, separately, unfoldings.
--
-- The two are separated by re-running 'freeNamesIfDecl' with the unfolding
-- items removed: the difference is exactly the names contributed by unfoldings.
declRefs :: ModIface -> [(Module, NeededReason, Walk)]
declRefs iface = concatMap refsFor (declsOf iface)
  where
    refsFor decl =
      let label = declLabel decl
          allNames = freeNamesIfDecl decl
          nonUnfoldNames = freeNamesIfDecl (withoutUnfoldings decl)
          unfoldNames = allNames `minusNameSet` nonUnfoldNames
      in typeRefs label nonUnfoldNames ++ unfoldRefs label unfoldNames

    typeRefs label names =
      [ (m, MentionedInType label, Expand)
      | name <- nameSetElemsStable names
      , m <- maybeToList (nameModule_maybe name)
      ]

    unfoldRefs label names =
      [ (m, MentionedInUnfolding label, Expand)
      | name <- nameSetElemsStable names
      , m <- maybeToList (nameModule_maybe name)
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
instRefs :: ModIface -> [(Module, NeededReason, Walk)]
instRefs iface =
  [ (m, InstanceInScope (occNameString (nameOccName (ifInstCls inst))), Expand)
  | inst <- mi_insts iface
  , name <- ifInstCls inst : ifDFun inst : tyConNames inst
  , m <- maybeToList (nameModule_maybe name)
  ]
  where
    tyConNames inst =
      [ ifaceTyConName tc
      | Just tc <- ifInstTys inst
      ]

-- ---------------------------------------------------------------------------
-- Phase 2: reason attribution
-- ---------------------------------------------------------------------------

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
refineReason :: RootInfo -> ModIface -> [NeededReason] -> [NeededReason]
refineReason info iface existing =
  nub (precise ++ existing)
  where
    precise = orphanInstances ++ familyInstances ++ orphanRules

    orphanInstances =
      [ OrphanInstanceOfClass (occNameString (nameOccName cls))
      | inst <- mi_insts iface
      , isOrphan (ifInstOrph inst)
      , let cls = ifInstCls inst
      , cls `Set.member` info.rootClasses
      ]

    familyInstances =
      [ FamilyInstanceForFamily (occNameString (nameOccName fam))
      | fi <- mi_fam_insts iface
      , let fam = ifFamInstFam fi
      , fam `Set.member` info.rootFamilies
      ]

    orphanRules =
      [ RuleMentionsUsedDefinition (unpackFS (ifRuleName rule))
      | rule <- mi_rules iface
      , mentionsUsedDefinition rule
      ]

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

    go acc _ _ [] = pure acc
    go acc cache expanded ((m, reason, walk) : rest)
      | key == rootKey = go acc cache expanded rest
      | otherwise = do
          (cache', mIface) <- getIface load cache key m
          case mIface of
            Nothing -> go (insertReason key reason acc) cache' expanded rest
            Just iface -> do
              let accWithReason = insertReason key reason acc
              case walk of
                Inspect -> do
                  let accRefined =
                        Map.insert key (refineReason info iface (reasonsFor key accWithReason)) accWithReason
                  go accRefined cache' expanded rest
                Expand
                  | key `Set.member` expanded -> go accWithReason cache' expanded rest
                  | otherwise -> do
                      go accWithReason cache' (Set.insert key expanded) (closureRefs iface ++ rest)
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

insertReason :: Key -> NeededReason -> Map Key [NeededReason] -> Map Key [NeededReason]
insertReason key reason = Map.insertWith (\new old -> nub (new ++ old)) key [reason]

-- | The first goal of the requirement: the needed modules as a deduplicated
-- list of @(UnitId, ModuleName)@.
neededModuleList :: LoadIface -> ModIface -> IO [(UnitId, ModuleName)]
neededModuleList load iface = Map.keys <$> neededMods load iface

neededModsWithReasons :: LoadIface -> ModIface -> IO NeedResult
neededModsWithReasons load iface = do
  mods <- neededMods load iface
  pure NeedResult { nrModules = mods, nrFiles = neededFiles iface }
