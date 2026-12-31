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
#else
import GhcPlugins
#endif

import Data.Maybe

import Foreign.Storable.Generic.Plugin.Internal
import Data.IORef
import Data.List
import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)

import Foreign.Storable.Generic.Plugin.Internal.Error
import Foreign.Storable.Generic.Plugin.Internal.Predicates (isGStorableMethodId)
import Foreign.Storable.Generic.Plugin.Internal.Types (getGStorableType, hasGStorableConstraints)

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

substitutionPass :: Flags -> IORef [[Type]] -> IORef (VarEnv InlinePragma) -> CoreToDo
substitutionPass flags order deferred = CoreDoPluginPass "GStorable - substitution" $ \guts -> do
    result <- gstorableSubstitution flags order guts
    methods <- liftIO $ readIORef deferred
    let restore i = maybe i (setInlinePragma i) (lookupVarEnv methods i)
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

-- Keep both derived INLINE methods and ordinary handwritten methods out
-- of same-module callers until their layouts have been simplified. Run
-- again after specialisation for new concrete methods. Remember the exact
-- pragma and leave NOINLINE and phase-controlled pragmas alone.
deferInlining :: IORef (VarEnv InlinePragma) -> CoreToDo
deferInlining deferred = CoreDoPluginPass "GStorable - defer inlining" $ \guts -> do
    let methods = [(i, idInlinePragma i) | i <- bindersOfBinds (mg_binds guts), eligible i]
        delay i | eligible i = setInlineActivation i NeverActive
                | otherwise = i
    liftIO $ modifyIORef' deferred (\env -> extendVarEnvList env methods)
    return (mapTopBinders (delay . clearProvisionalLoopBreaker) guts)
  where
    eligible i = isGStorableMethodId i
              && (isDefaultInlinePragma pragma || isInlinePragma pragma)
              && isAlwaysActive (inlinePragmaActivation pragma)
              && not (hasGStorableConstraints (varType i))
              && maybe False noFreeVarsOfType (getGStorableType (varType i))
      where
        pragma = idInlinePragma i

    -- Before occurrence analysis, desugared recursive groups can mark
    -- even INLINE binders as loop breakers. Clear these temporary marks
    -- for Core Lint. The first simplifier recomputes occurrence information.
    clearProvisionalLoopBreaker i
        | isStrongLoopBreaker (idOccInfo i), isInlinePragma (idInlinePragma i)
        = zapIdOccInfo i
        | otherwise = i

putPasses :: Flags -> [CoreToDo] -> Int -> Int -> CoreM [CoreToDo]
putPasses flags todos ph0 sp = do
    order <- liftIO $ newIORef []
    deferred <- liftIO $ newIORef emptyVarEnv
    let (before_spec,after_spec)   = splitAt sp  todos
        (before_ph0 ,after_ph0)    = splitAt (ph0-sp) after_spec
        ordering   = orderingPass flags order
        substitute = substitutionPass flags order deferred
        new_todos = deferInlining deferred :
            concat [before_spec, [deferInlining deferred, ordering], before_ph0, [substitute], after_ph0]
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
