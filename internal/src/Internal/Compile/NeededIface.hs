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
--   * case 4 (instances)     — @mi_insts@ of the classes mentioned so far
--   * case 5 (exports)       — @mi_exports@ seem to be included in @mi_usages@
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
  ifaceDeclImplicitBndrs,
  freeNamesIfRule,
  )
#if __GLASGOW_HASKELL__ < 914
import GHC.Iface.Syntax (IfaceDeclBoxed (..))
#endif
import GHC.Iface.Type (IfaceTyCon (..))
import GHC.Types.Name (Name, nameModule_maybe, nameOccName)
import GHC.Types.Name.Occurrence (OccName, occNameString)
import GHC.Types.Name.Set (NameSet, minusNameSet, nameSetElemsStable)
import GHC.Unit (Definite (..), GenUnit (..), Module, UnitId, mkModule, moduleName, moduleUnitId)
import GHC.Unit.Module.Deps (Usage (..), dep_orphs)
import GHC.Unit.Module.ModIface (
  ModIface,
  mi_decls,
  mi_deps,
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
  | -- | An entity reference, and how it was reached
    EntityRef RefKind Module OccName

-- | How an entity was reached. This matters because reaching a class through
-- its use in a type or through one of its methods puts its instances in scope
-- (case 4), whereas merely naming the class in an instance declaration does
-- not: defining @instance C M@ does not make @C@'s other instances relevant.
data RefKind
  = -- | mentioned by a declaration's type (or an instance head/context)
    TypeMention
  | -- | listed in @usg_entities@
    UsageMention
  deriving stock (Eq, Show)

-- | References recorded directly in @iface@'s own interface fields.
--
-- Instances are not included here: they depend on which classes are in scope,
-- which is computed in 'neededMods'.
selfRefs :: ModIface -> [Reference]
selfRefs iface =
  usageRefs ++ orphanRefs ++ declRefs iface ++ usedEntityRefs iface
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

-- | The entities @M@ actually uses, from @usg_entities@.
usedEntityRefs :: ModIface -> [Reference]
usedEntityRefs iface =
  [ EntityRef UsageMention (mkHomeModule uid mn) occ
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
-- recorded) and an entity reference (so the declaration can be analyzed if that
-- entity is needed). Compiler-generated names only yield the module reference.
--
-- Compiler-generated declarations are skipped entirely. They are not types or
-- contexts the user wrote: @$fCM@ is the dfun of M's own @instance C M@, and
-- taking its @C.C M@ type as "M mentions C" would put @C@ in scope and, through
-- case 4, drag in every orphan instance of @C@ and their head types. Defining
-- an instance is not using its class; using the class (@cval@, or a @C a =>@
-- context) is.
declRefs :: ModIface -> [Reference]
declRefs iface =
  concatMap (declWork iface) [d | d <- declsOf iface, not (isGeneratedDecl d)]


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
    [ ModuleRef m reason : entityRef name m
    | name <- nameSetElemsStable names
    , Just m <- [nameModule_maybe name]
    , keyOfModule m /= owner
    ]
  where
    -- A compiler-generated name is recorded as a module reference but is not
    -- an entity to walk: there is no user declaration behind it.
    entityRef name m
      | isGeneratedName name = []
      | otherwise = [EntityRef TypeMention m (nameOccName name)]

-- | A name GHC generated (@$f...@ dfuns, @$tc...@ reps, @$trModule@, ...),
-- never one the user wrote.
isGeneratedName :: Name -> Bool
isGeneratedName name =
  case occNameString (nameOccName name) of
    ('$' : _) -> True
    _ -> False

-- | A declaration whose name GHC generated, never a user definition.
isGeneratedDecl :: IfaceDecl -> Bool
isGeneratedDecl = isGeneratedName . ifName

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

-- | The class a declaration introduces, if any.
--
-- Only a class declaration introduces a class. A class merely *mentioned* in a
-- type is not classified here: every mentioned name becomes an entity, and when
-- that entity's declaration is walked this function reports the class. So the
-- in-scope set stays a set of classes, not of arbitrary type constructors.
ownClassName :: IfaceDecl -> [Name]
ownClassName decl = case decl of
  IfaceClass {} -> [ifName decl]
  _ -> []

-- | Modules mentioned by the instances whose class is in scope.
--
-- Case 4 is about the instances in scope of a class mentioned by the types or
-- contexts of the needed entities. Only those instances are relevant: scanning
-- every instance of every loaded module would report classes that M never
-- mentions (for example an instance of @C2@ alongside one of @C@), and with
-- them modules M does not need.
--
-- @done@ is the set of dfuns already scheduled, so re-scanning a module after
-- the in-scope class set widens does not process an instance twice.
--
-- The instance context is not stored in 'IfaceClsInst'; it lives on the dfun
-- declaration, so the dfun is an entity reference (walking it yields the
-- context's types).
instanceRefs :: Set Name -> Set Name -> ModIface -> (Set Name, [Reference])
instanceRefs inScope done0 iface = foldl collect (done0, []) (mi_insts iface)
  where
    collect (done, refs) inst
      | ifInstCls inst `Set.notMember` inScope = (done, refs)
      | ifDFun inst `Set.member` done = (done, refs)
      | otherwise = (Set.insert (ifDFun inst) done, instRefs inst ++ refs)

    instRefs inst =
      [ ModuleRef m (InstanceInScope (occNameString (nameOccName (ifInstCls inst))))
      | name <- ifInstCls inst : ifDFun inst : tyConNames inst
      , Just m <- [nameModule_maybe name]
      ]
        ++ [ EntityRef TypeMention m (nameOccName name)
           | name <- ifInstCls inst : ifDFun inst : tyConNames inst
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

-- | Prediction state.
data State = State
  { stAcc :: Map Key [NeededReason]
  -- ^ reasons encountered so far
  , stCache :: Map Key (Maybe ModIface)
  -- ^ loaded interfaces
  , stWalked :: Set (Key, OccName)
  -- ^ entities whose declarations have been walked
  , stMentioned :: Set Name
  -- ^ classes mentioned by the types/contexts walked so far (case 4 scope)
  , stInstDone :: Set Name
  -- ^ dfuns of the instances already scheduled
  }

-- | Predict the needed modules, following the interface closure with @load@.
neededMods :: LoadIface -> ModIface -> IO (Map (UnitId, ModuleName) [NeededReason])
neededMods load root = go st1 (selfRefs root ++ refs)
  where
    rootKey = keyOfModule (mi_module root)
    info = rootInfo root

    -- Classes defined by M's own declarations are in scope from the start.
    -- A class merely mentioned in a type enters scope when that class's own
    -- declaration is walked (see stepEntity).
    rootScope = Set.fromList (concatMap ownClassName (declsOf root))

    st0 =
      State
        { stAcc = Map.empty
        , stCache = Map.singleton rootKey (Just root)
        , stWalked = Set.empty
        , stMentioned = rootScope
        , stInstDone = Set.empty
        }

    (st1, refs) = scheduleInstances st0 [root]

    -- @go st work@ computes the needed modules and reasons.
    --
    -- * @st.stAcc@ reasons encountered so far
    -- * @st.stCache@ loaded interfaces so far
    -- * @st.stWalked@ entities whose declarations have been walked
    -- * @st.stMentioned@ classes whose instances are in scope
    -- * @st.stInstDone@ dfuns already scheduled
    -- * @work@ references to analyse next
    --
    go st [] = pure st.stAcc
    go st (work : rest) =
      case work of
        ModuleRef m reason -> stepModule st m reason rest
        EntityRef kind m occ -> stepEntity st kind m occ rest

    -- A module reference: record it, schedule the in-scope instances it
    -- defines, and (for an orphan module) look for rules. Its declarations are
    -- not walked here: only needed entities are.
    stepModule st m reason rest
      | key == rootKey = go st rest
      | otherwise = do
          (st1', mIface) <- getIface load st key m
          let st2 = st1' { stAcc = insertReasons key [reason] st1'.stAcc }
          case mIface of
            Nothing -> go st2 rest
            Just iface ->
              case reason of
                -- GHC loads orphan modules for their instances and rules; the
                -- module is reported as an orphan, not via case 4.
                OrphanModule ->
                  go
                    st2
                      { stAcc = insertReasons key (neededByRules info iface) st2.stAcc
                      }
                    rest
                _ -> do
                  let (st3, refs') = scheduleInstances st2 [iface]
                  go st3 (refs' ++ rest)
      where
        key = keyOfModule m

    -- A needed entity: walk that declaration's type (case 3) and unfolding
    -- (case 8). A class its type or context mentions makes that class's
    -- instances in scope (case 4), so a wider scope re-scans the interfaces
    -- already loaded.
    stepEntity st kind m occ rest
      | key == rootKey = go st rest
      | ent `Set.member` st.stWalked = go st rest
      | otherwise = do
          (st1', mIface) <- getIface load st key m
          let st2 = st1' { stWalked = Set.insert ent st1'.stWalked }
          case mIface of
            Nothing -> go st2 rest
            Just iface ->
              case Map.lookup occ (declMap iface) of
                Nothing -> go st2 rest
                Just decl ->
                  let mentioned' = st2.stMentioned <> scopedClass kind decl occ
                   in if mentioned' == st2.stMentioned
                        then go st2 (declWork iface decl ++ rest)
                        else do
                          let st3 = st2 { stMentioned = mentioned' }
                              (st4, refs') = scheduleInstances st3 (loadedIfaces st3)
                          go st4 (declWork iface decl ++ refs' ++ rest)
      where
        key = keyOfModule m
        ent = (key, occ)

-- | The class, if any, that reaching this declaration puts in scope.
--
-- Reaching a *class* declaration puts it in scope only when it was reached as
-- a type mention or through one of its methods. Reaching it by its own name
-- from @usg_entities@ is what defining @instance C M@ records, and must not
-- widen the instance scope.
scopedClass :: RefKind -> IfaceDecl -> OccName -> Set Name
scopedClass kind decl occ =
  case decl of
    IfaceClass {}
      | kind == TypeMention || occ /= nameOccName (ifName decl) ->
          Set.singleton (ifName decl)
    _ -> Set.empty

-- | Schedule the in-scope instances of the given interfaces.
scheduleInstances :: State -> [ModIface] -> (State, [Reference])
scheduleInstances st ifaces =
  let scan (done, refs) iface =
        let (done2, refs2) = instanceRefs st.stMentioned done iface
         in (done2, refs2 ++ refs)
      (doneTotal, refsTotal) = foldl scan (st.stInstDone, []) ifaces
   in (st { stInstDone = doneTotal }, refsTotal)

-- | Interfaces loaded so far.
loadedIfaces :: State -> [ModIface]
loadedIfaces st = [iface | Just iface <- Map.elems st.stCache]

declMap :: ModIface -> Map OccName IfaceDecl
declMap iface =
  Map.fromList
    ( [ (nameOccName (ifName decl), decl)
      | decl <- declsOf iface
      ]
        ++ [ (occ, decl)
           | decl <- declsOf iface
           , occ <- ifaceDeclImplicitBndrs decl
           ]
    )

getIface :: LoadIface -> State -> Key -> Module -> IO (State, Maybe ModIface)
getIface load st key m =
  case Map.lookup key st.stCache of
    Just iface -> pure (st, iface)
    Nothing -> do
      iface <- load m
      pure (st { stCache = Map.insert key iface st.stCache }, iface)

insertReasons
  :: Key -> [NeededReason] -> Map Key [NeededReason] -> Map Key [NeededReason]
insertReasons key reasons =
    Map.insertWith (\new old -> nub (new ++ old)) key reasons
