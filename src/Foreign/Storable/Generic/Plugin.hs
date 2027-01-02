{-|
Module      : Foreign.Storable.Generic.Plugin
Copyright   : (c) Mateusz Kłoczko, 2016
License     : MIT
Maintainer  : mateusz.p.kloczko@gmail.com
Stability   : experimental
Portability : GHC-only

GHC Core plugin for optimising GStorable instances.
For more information please refer to generic-storable package.

How to enable:

    * use @-fplugin Foreign.Storable.Generic.Plugin@ option
    * add @\{\-\# OPTIONS_GHC -fplugin Foreign.Storable.Generic.Plugin \#\-\}@ to the compiled module.

-}
{-# LANGUAGE CPP #-}
module Foreign.Storable.Generic.Plugin (plugin) where

#if   MIN_VERSION_GLASGOW_HASKELL(9,14,2,0)
import GHC.Core.Opt.Simplify.Env (SimplMode (sm_phase), SimplPhase (SimplPhase))
import GHC.Core.Opt.Simplify (so_mode)
#elif MIN_VERSION_GLASGOW_HASKELL(9,6,1,0)
import GHC.Core.Opt.Simplify.Env (SimplMode (sm_phase))
import GHC.Core.Opt.Simplify (so_mode)
#endif
#if   MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
import GHC.Plugins
import GHC.Core.Opt.Arity (etaExpand)
#else
import GhcPlugins
import CoreArity (etaExpand)
#endif

#if MIN_VERSION_GLASGOW_HASKELL(9,14,0,0)
import GHC.Builtin.Names (knownNatClassName)
import GHC.Core.FVs (mkRuleInfo)
import GHC.Core.Opt.Monad (initRuleEnv)
import GHC.Core.Rules (getRules, roughTopNames)
#endif

import Data.Maybe
#if !MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
import Data.Int (Int32)
#endif

import Foreign.Storable.Generic.Plugin.Internal
import Foreign.Storable.Generic.Plugin.Internal.Compile (isLayoutCall)
import Data.IORef
import Data.List
import Control.Monad (unless, when)
import Control.Monad.IO.Class (liftIO)

import Foreign.Storable.Generic.Plugin.Internal.Error
import Foreign.Storable.Generic.Plugin.Internal.Predicates
    (isGStorableMethodId, isGStorableInstId, isSpecGStorableInstId,
     isSizeOfId, isAlignmentId, isPeekId, isPokeId)
import Foreign.Storable.Generic.Plugin.Internal.Types (getConcreteGStorableType, getGStorableInstType, getSizeType)

-- | The plugin itself.
plugin :: Plugin
plugin = defaultPlugin {
    installCoreToDos = install
#if MIN_VERSION_GLASGOW_HASKELL(8,6,1,0)
  , pluginRecompile = \_ -> pure NoForceRecompile
#endif
  }

defFlags = Flags Some False

orderingPass :: Flags -> IORef [[Type]] -> CoreToDo
orderingPass flags io_ref = CoreDoPluginPass "GStorable - type ordering"
                                (groupTypes flags io_ref)

canDefer :: InlinePragma -> Bool
canDefer pragma = isDefaultInlinePragma pragma || isInlinePragma pragma || isInlinablePragma pragma

-- Save the original inlining pragma and export status of each method.
type DeferredMethods = VarEnv (InlinePragma, Bool)

substitutionPass :: Flags -> IORef [[Type]] -> IORef DeferredMethods -> CoreToDo
substitutionPass flags order deferred = CoreDoPluginPass "GStorable - substitution" $ \guts -> do
    result <- gstorableSubstitution flags order guts
    methods <- liftIO $ readIORef deferred
    -- The simplifier can move a deferred body to a fresh State#
    -- worker, leaving the original method as a cast. The worker
    -- inherits NeverActive but has no entry in the saved environment.
    let workers = mkVarSet [w | (i, rhs) <- flattenBinds (mg_binds result)
                              , isJust (lookupVarEnv methods i)
                              , Just w <- [methodAlias rhs], isLocalId w
                              , getOccName i == getOccName w]
        restore i
            | Just (pragma, exported) <- lookupVarEnv methods i =
                setInlinePragma (if exported then i else setIdNotExported i) pragma
            | i `elemVarSet` workers
            , NeverActive <- inlinePragmaActivation (idInlinePragma i)
            , let enabled = setInlineActivation i AlwaysActive
            , let pragma = idInlinePragma enabled
            , canDefer pragma = enabled
            | otherwise = i
    return (mapTopBinders restore result)

-- | Checks whether the core pass is a simplifier phase 0.
isPhase0 :: CoreToDo
         -> Bool
#if MIN_VERSION_GLASGOW_HASKELL(9,6,0,0)
isPhase0 (CoreDoSimplify simpl_mode) = case sm_phase $ (so_mode simpl_mode) of
#else
isPhase0 (CoreDoSimplify iters simpl_mode) = case sm_phase $ simpl_mode of
#endif
#if MIN_VERSION_GLASGOW_HASKELL(9,14,2,0)
    SimplPhase (Phase 0) -> True
#else
    Phase 0 -> True
#endif
    _       -> False
isPhase0 _ = False

-- | Return the index of simplifier phase 0.
afterPhase0 :: [CoreToDo] -> Maybe Int
afterPhase0 todos = findIndex isPhase0 todos

-- | Checks whether the core pass is a specialising pass.
isSpecialize :: CoreToDo -> Bool
isSpecialize CoreDoSpecialising = True
isSpecialize _                  = False

-- | Return the index of the specialising pass.
afterSpecialize :: [CoreToDo] -> Maybe Int
afterSpecialize todos = findIndex isSpecialize todos

-- | Set the verbosity and ToCrash flags based on supplied arguments.
setOpts :: Flags -> String -> Flags
setOpts (Flags _    crash) "-v0"    = Flags None crash
setOpts (Flags _    crash) "-v1"    = Flags Some crash
setOpts (Flags _    crash) "-v2"    = Flags All  crash
setOpts (Flags verb _    ) "-crash" = Flags verb True
setOpts flags              opt      = flags

-- | Parse command line options.
parseOpts :: [CommandLineOption] -> Flags
parseOpts opts = foldl' setOpts defFlags opts


mapTopBinders :: (Id -> Id) -> ModGuts -> ModGuts
mapTopBinders f guts = guts {mg_binds = map prepare (mg_binds guts)}
  where
    prepare (NonRec i e) = NonRec (f i) e
    prepare (Rec pairs) = Rec [(f i, e) | (i, e) <- pairs]

-- Report the original methods before the first simplifier can turn a
-- polymorphic peek or poke into a State# worker. A SPECIALIZE instance
-- may coexist with the general dictionary, so this is informational.
reportSkippedMethods :: Flags -> ModGuts -> CoreM ()
reportSkippedMethods (Flags None _) _ = return ()
reportSkippedMethods _ guts = unless (null skipped) $
    putMsg $ text "Skipping polymorphic GStorable methods"
          $$ nest 4 (vcat [ppr i <+> text "::" <+> ppr (varType i) | i <- skipped])
  where
    skipped = [i | i <- bindersOfBinds (mg_binds guts), isGStorableMethodId i
                 , isNothing (getConcreteGStorableType (varType i))]

-- GHC 9.14 can give the SPECIALIZE rule and a caller different names
-- for identical dictionaries. Expose a simple dictionary application
-- on the LHS so GHC can compare the evidence when matching the rule.
exposeEvidence :: ModGuts -> CoreM ModGuts
#if MIN_VERSION_GLASGOW_HASKELL(9,14,0,0)
exposeEvidence guts = do
    rules <- initRuleEnv guts
    return (exposeInstanceRules (getRules rules) guts)

exposeInstanceRules :: (Id -> [CoreRule]) -> ModGuts -> ModGuts
exposeInstanceRules importedRules guts = mapTopBinders fixRules guts
  where
    -- Specialising P (P a) can put the evidence for P a in the same
    -- Rec as the outer instance. Follow only trivial dictionary
    -- applications, stopping at an actual cycle.
    evidence = mkVarEnv
        [(i, (f, args)) | (i, rhs) <- flattenBinds (mg_binds guts)
                        , isDefaultInlinePragma (idInlinePragma i)
                        , (Var f, args) <- [collectArgs rhs]
                        , (isDFunId f && all exprIsTrivial args) || literalNat f args]

    -- A KnownNat literal uses the dictionary constructor directly.
    -- Keep the cast and the type argument so a rule for one amount
    -- of padding cannot match another.
    literalNat f args
        | Just dc <- isDataConWorkId_maybe f
        , tyConName (dataConTyCon dc) == knownNatClassName
        , [Type _, Cast (App (Var ns) (Lit _)) _] <- args
        = isDataConWorkId ns
    literalNat _ _ = False

    expose seen e@(Var i)
        | not (i `elemVarSet` seen)
        , Just (f, args) <- lookupVarEnv evidence i =
            let seen' = extendVarSet seen i
                args' = map (expose seen') args
            in fromMaybe (mkApps (Var f) args') (specialised seen' f args')
    expose _ e = e

    -- The simplifier can specialise the inner dictionary before
    -- considering the outer rule. Match only a complete, identical
    -- application covered by an unconditional instance rule.
    instanceRules = mkVarEnv [(i, idCoreRules i) | i <- bindersOfBinds (mg_binds guts),
                                                    isGStorableInstId i]
    specialised seen f args = do
        let rules | isGlobalId f, isGStorableInstId f = importedRules f
                  | otherwise = fromMaybe [] (lookupVarEnv instanceRules f)
        listToMaybe [Var spec | Rule{ru_act = act, ru_bndrs = [], ru_args = lhs,
                                     ru_rhs = Var spec} <- rules
                              , isAlwaysActive act
                              -- Exported names can acquire the enclosing
                              -- dictionary's prefix during tidying.
                              , isSpecGStorableInstId spec ||
                                (isGlobalId spec && isGStorableInstId spec &&
                                 isJust (getGStorableInstType (varType spec)))
                              , length args == length lhs
                              , and (zipWith cheapEqExpr args (map (expose seen) lhs))]

    fixRules i
        | isGStorableInstId i, rules@(_:_) <- idCoreRules i =
            setIdSpecialisation i (mkRuleInfo (map expand rules))
        | otherwise = i
    expand r@Rule{ru_bndrs = [], ru_args = args, ru_rhs = Var spec}
        | isSpecGStorableInstId spec =
            let args' = map (expose emptyVarSet) args
            in r{ru_args = args', ru_rough = roughTopNames args'}
    expand r = r
#else
exposeEvidence = return
#endif

-- A SPECIALIZE instance can hold partially applied polymorphic methods
-- in its dictionary. The first simplifier can inline these into callers
-- before GHC creates any specialised bindings. Older GHCs may never
-- create a specialised peek or poke. Give each field a concrete binder
-- up front and use it in the dictionary unfolding as well as its RHS.
exposeSpecialised :: ModGuts -> CoreM ModGuts
exposeSpecialised guts = do
    binds <- concat <$> mapM expand (mg_binds guts)
    return guts {mg_binds = binds}
  where
    expand (NonRec i e) = map (uncurry NonRec) <$> expose (i, e)
    expand (Rec pairs) = do
        pairs' <- concat <$> mapM expose pairs
        return [Rec pairs']

    expose (i, rhs)
        | isSpecGStorableInstId i
        , Just t <- getGStorableInstType (varType i), noFreeVarsOfType t
        , u@DFunUnfolding{df_bndrs = [], df_con = dc} <- realIdUnfolding i
        , (con@(Var mk), [ty@(Type _), size, align, peek, poke]) <- collectArgs rhs
        , mk == dataConWorkId dc
        , and (zipWith applied [isSizeOfId, isAlignmentId, isPeekId, isPokeId] [size, align, peek, poke])
        = do
            methods <- sequence [method "$s$cgsizeOf" 1 size, method "$s$cgalignment" 1 align,
                                 method "$s$cgpeekByteOff" 2 peek, method "$s$cgpokeByteOff" 3 poke]
            let args = ty : map (Var . fst) methods
                dict = setIdUnfolding i u{df_args = args}
            return (methods ++ [(dict, mkApps con args)])
    expose pair = return [pair]

    applied p e = case collectArgs e of
        (Var f, _ : _) -> p f
        _ -> False

    method name arity e = do
        i <- mkSysLocalM (fsLit name)
#if MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
               manyDataConTy
#endif
               (exprType e)
        return (i, etaExpand arity e)

-- Keep both derived INLINE methods and ordinary handwritten methods out
-- of same-module callers until their layouts have been simplified. Run
-- again after specialisation for new concrete methods. Remember the exact
-- pragma and leave NOINLINE and phase-controlled pragmas alone.
deferInlining :: IORef DeferredMethods -> ModGuts -> CoreM ModGuts
deferInlining deferred guts = do
    let methods = [(i, (idInlinePragma i, isExportedId i))
                  | i <- bindersOfBinds (mg_binds guts), eligible i]
        delayed = mkVarSet (map fst methods)
        -- Prevent shorting out an exported alias such as readT = peekByteOff.
        -- The method must retain its identity until its layout is folded.
        delay i | i `elemVarSet` delayed = setIdExported (setInlineActivation i NeverActive)
                | otherwise = i
    liftIO $ modifyIORef' deferred (\env -> extendVarEnvList env methods)
    return (mapTopBinders (delay . clearProvisionalLoopBreaker) guts)
  where
    eligible i = isGStorableMethodId i
              && canDefer pragma
              && isAlwaysActive (inlinePragmaActivation pragma)
              && isJust (getConcreteGStorableType (varType i))
      where
        pragma = idInlinePragma i

    -- Before occurrence analysis, desugared recursive groups can mark
    -- even INLINE binders as loop breakers. Clear these temporary marks
    -- for Core Lint. The first simplifier recomputes occurrence information.
    clearProvisionalLoopBreaker i
        | isStrongLoopBreaker (idOccInfo i), isInlinePragma (idInlinePragma i)
        = zapIdOccInfo i
        | otherwise = i

-- On older GHCs, specialising a caller can put otherwise independent
-- methods in one recursive group. Keep the group intact.
mapBindingRhs :: (Id -> CoreExpr -> CoreExpr) -> CoreBind -> CoreBind
mapBindingRhs f (NonRec i rhs) = NonRec i (f i rhs)
mapBindingRhs f (Rec pairs) = Rec [(i, f i rhs) | (i, rhs) <- pairs]

-- Under -fhpc a newtype method can have a generated name and no
-- INLINE pragma. Only follow such aliases to an approved INLINE
-- method or a constant, preserving the newtype casts and ticks.
importedMethod :: Id -> Maybe CoreExpr
importedMethod = follow emptyVarSet
  where
    follow seen f
        | f `elemVarSet` seen = Nothing
        | isGlobalId f
        , isAlwaysActive (inlinePragmaActivation (idInlinePragma f))
        , isInlinePragma (idInlinePragma f)
        , CoreUnfolding{uf_tmpl = template} <- idUnfolding f = Just template
        | otherwise = generated f >>= method (extendVarSet seen f)
    method seen (Tick t e) = Tick t <$> method seen e
    method seen (Cast e co) = (`Cast` co) <$> method seen e
    method seen (Var v) = follow seen v
    method _ (Lam x e) = Lam x <$> value e
    method _ _ = Nothing
    value (Tick t e) = Tick t <$> value e
    value (Var v) = generated v >>= literal
    value e = literal e
    literal e
        | App (Var box) (Lit _) <- stripTicksE (const True) e
        , box == dataConWorkId intDataCon = Just e
        | otherwise = Nothing
    generated v
        | isGlobalId v, isGStorableInstId v || isSpecGStorableInstId v
        , isDefaultInlinePragma (idInlinePragma v)
        , CoreUnfolding{uf_tmpl = rhs} <- idUnfolding v = Just rhs
        | otherwise = Nothing

methodAlias :: CoreExpr -> Maybe Id
methodAlias (Tick _ e) = methodAlias e
methodAlias (Cast e _) = methodAlias e
methodAlias (Var f) = Just f
methodAlias _ = Nothing

-- A newtype can alias an imported method under a cast. The simplifier
-- can also float the body of a local method into a State# worker. Prepare
-- that worker even though its type no longer mentions the IO constructor.
exposeImportedMethods :: CoreProgram -> CoreProgram
exposeImportedMethods binds = map (mapBindingRhs expose) binds
  where
    concrete i = isGStorableMethodId i && isJust (getConcreteGStorableType (varType i))
    workers = mkVarSet [w | (i, rhs) <- flattenBinds binds, concrete i,
                             Just w <- [methodAlias rhs], isLocalId w, isGStorableMethodId w]

    expose i rhs
        | concrete i = go rhs
        -- GHC may have just specialised an imported method locally.
        -- Its body can still use the field's exported layout aliases.
        | i `elemVarSet` workers || isSpecGStorableInstId i = exposeLayouts emptyVarSet rhs
        | isLayoutCall rhs = exposeLayouts emptyVarSet rhs
        | otherwise = rhs

    go (Tick t e) = Tick t (go e)
    go (Cast e co) = Cast (go e) co
    go (Var f) | Just template <- importedMethod f = exposeLayouts (unitVarSet f) template
    go e = exposeLayouts emptyVarSet e

-- An imported record can itself contain a derived record. Older GHCs
-- sometimes leave its size or alignment call inside the outer layout.
-- Use the exported INLINE body so the evaluator does not need a dynamic
-- object file for the defining module. Stop at a recursive reference.
exposeLayouts :: VarSet -> CoreExpr -> CoreExpr
exposeLayouts seen = go
  where
    go (Var f)
        | not (f `elemVarSet` seen)
        , isGlobalId f
        -- GHC can replace an exported field method with a user alias.
        -- Its INLINE body and concrete signature survive the rename.
        , let generic = isGStorableInstId f || isSpecGStorableInstId f
        , maybe False noFreeVarsOfType (getSizeType (varType f)) ||
          (generic && isDefaultInlinePragma (idInlinePragma f))
        , Just template <- importedMethod f
        = exposeLayouts (extendVarSet seen f) template
    go (App f x) = App (go f) (go x)
    go (Lam i body) = Lam i (go body)
    go (Let b body) = Let (mapBindingRhs (const go) b) (go body)
#if !MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
    -- GHC 8.2 and 8.4 can pass a KnownNat field count to a join point
    -- from each arm of a case on an Integer literal. Expose its small
    -- constructor so the simplifier sees a single constant argument.
    -- Only use counts that fit an Int# on both 32- and 64-bit targets.
    go (Case (Lit (LitInteger n _)) b t alts)
        | n >= 0, n <= toInteger (maxBound :: Int32)
        , [con] <- [c | (DataAlt c, [_], _) <- alts, occNameString (getOccName c) == "S#"]
        = Case (App (Var (dataConWorkId con)) (Lit (MachInt n))) b t (map visit alts)
#endif
    go (Case scrut b t alts) = Case (go scrut) b t (map visit alts)
    go (Cast e co) = Cast (go e) co
    go (Tick t e) = Tick t (go e)
    go e = e
#if MIN_VERSION_GLASGOW_HASKELL(9,2,0,0)
    visit (Alt a xs rhs) = Alt a xs (go rhs)
#else
    visit (a, xs, rhs) = (a, xs, go rhs)
#endif

putPasses :: Flags -> [CoreToDo] -> Int -> Int -> CoreM [CoreToDo]
putPasses flags todos ph0 sp = do
    order <- liftIO $ newIORef []
    deferred <- liftIO $ newIORef emptyVarEnv
    let (before_spec,after_spec)   = splitAt sp  todos
        (before_ph0 ,after_ph0)    = splitAt (ph0-sp) after_spec
        ordering   = orderingPass flags order
        substitute = substitutionPass flags order deferred
        prepare = CoreDoPluginPass "GStorable - defer inlining" $ \guts -> do
            reportSkippedMethods flags guts
            exposeEvidence guts >>= exposeSpecialised >>= deferInlining deferred
        special = CoreDoPluginPass "GStorable - defer specialisations" $ \guts ->
            deferInlining deferred guts {mg_binds = exposeImportedMethods (mg_binds guts)}
        -- Inlining a specialised instance can reveal more imported
        -- field layouts, sometimes in separate top-level bindings.
        -- Expose them while the next simplifier can still reduce them.
        fields = CoreDoPluginPass "GStorable - expose field layouts" $ \guts ->
            return guts {mg_binds = exposeImportedMethods (mg_binds guts)}
        prepareFields (t@CoreDoSimplify{} : ts) = t : fields : ts
        prepareFields (t : ts) = t : prepareFields ts
        prepareFields [] = []
        new_todos = prepare : concat [before_spec, [special, ordering], prepareFields before_ph0,
                                      [substitute], after_ph0]
    return new_todos

-- | Inform about installation errors.
install_err :: Flags -> CoreM ()
install_err flags = do
    let (Flags verb to_crash) = flags
        printer = case verb of
            None  -> return ()
            other -> putMsg $ text "The GStorable plugin requires simplifier phases with inlining and rules on, as well as a specialiser phase."
                          $$ text "Try to compile the code with -O1 or -O2 optimisation flags."
    printer
    when to_crash $ (return $ error "Crashing...")



install :: [CommandLineOption] -> [CoreToDo] -> CoreM [CoreToDo]
install opts todos = do
    dyn_flags <- getDynFlags
#if MIN_VERSION_GLASGOW_HASKELL(9,4,0,0)
    let opt_level = llvmOptLevel dyn_flags
#else
    let opt_level = optLevel dyn_flags
#endif
        flags     = parseOpts opts
        m_phase0  = afterPhase0     todos
        m_spec    = afterSpecialize todos

    case (m_phase0, m_spec, opt_level) of
        (_       ,_       ,0) -> install_err flags >> return todos
        (Just ph0, Just sp,_) -> putPasses   flags todos (ph0+1) (sp+1)
        (_       ,_       ,_) -> install_err flags >> return todos
