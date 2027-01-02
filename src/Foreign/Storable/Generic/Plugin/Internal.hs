{-|
Module      : Foreign.Storable.Generic.Plugin.Internal
Copyright   : (c) Mateusz Kłoczko, 2016
License     : MIT
Maintainer  : mateusz.p.kloczko@gmail.com
Stability   : experimental
Portability : GHC-only

Contains methods for calculating type ordering and performing the compile-substitution optimisation.

-}
{-#LANGUAGE CPP #-}

module Foreign.Storable.Generic.Plugin.Internal
    ( groupTypes
    , gstorableSubstitution)
where

-- Management of Core.

import Prelude hiding ((<>))

#if MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
import GHC.Plugins (mkVarEnv, lookupVarEnv, noFreeVarsOfType, stripTicksTopE, flattenBinds)
import GHC.Core          (Bind(..),Expr(..), CoreExpr, CoreBind, CoreProgram, Alt, collectArgs)
import GHC.Types.Literal (Literal(..))
import GHC.Types.Id      (isLocalId, isGlobalId,Id, modifyInlinePragma, setInlinePragma, idInfo)
import GHC.Types.Id.Info
import GHC.Types.Var             (Var(..))
import GHC.Types.Name            (getOccName,mkOccName)
import GHC.Types.Name.Occurrence (OccName(..), occNameString)
import qualified GHC.Types.Name as N (varName)
import GHC.Types.SrcLoc (noSrcSpan)
import GHC.Types.Unique (getUnique)
import GHC.Driver.Main (hscCompileCoreExpr, getHscEnv)
#if MIN_VERSION_GLASGOW_HASKELL(9,2,0,0)
import GHC.Driver.Env.Types (HscEnv)
import GHC.Unit.Module.ModGuts (ModGuts(..))
#else
import GHC.Driver.Types (HscEnv,ModGuts(..))
#endif
#if MIN_VERSION_GLASGOW_HASKELL(9,6,0,0)
import GHC.Core.Opt.Pipeline.Types (CoreToDo(..))
#else
import GHC.Core.Opt.Monad (CoreToDo(..))
#endif
import GHC.Core.Opt.Monad
    (CoreM, getHscEnv, getDynFlags, putMsg, putMsgS)
import GHC.Types.Basic (CompilerPhase(..))
import GHC.Core.Type (isAlgType, splitTyConApp_maybe)
import GHC.Core.TyCon (tyConKind, algTyConRhs, visibleDataCons)
import GHC.Core.TyCo.Rep (Type(..))
#if MIN_VERSION_GLASGOW_HASKELL(9,6,0,0)
import GHC.Types.Var (PiTyBinder(..))
#define TyBinder PiTyBinder
#else
import GHC.Core.TyCo.Rep (TyBinder(..))
#endif
import GHC.Builtin.Types   (intDataCon)
import GHC.Core.DataCon    (dataConWorkId,dataConOrigArgTys)
import GHC.Core.Make       (mkWildValBinder)
import GHC.Utils.Outputable
    (cat, ppr, SDoc, showSDocUnsafe,
     ($$), ($+$), hsep, vcat, empty,text,
     (<>), (<+>), nest, int, colon,hcat, comma,
     punctuate, fsep)
import GHC.Core.Opt.Monad (putMsg, putMsgS)
#elif MIN_VERSION_GLASGOW_HASKELL(8,2,1,0)
import GhcPlugins (mkVarEnv, lookupVarEnv, noFreeVarsOfType, stripTicksTopE, flattenBinds)
import CoreSyn (Bind(..),Expr(..), CoreExpr, CoreBind, CoreProgram, Alt, collectArgs)
import Literal (Literal(..))
import Id  (isLocalId, isGlobalId,Id, modifyInlinePragma, setInlinePragma, idInfo)
import IdInfo
import Var (Var(..))
import Name (getOccName,mkOccName)
import OccName (OccName(..), occNameString)
import qualified Name as N (varName)
import SrcLoc (noSrcSpan)
import Unique (getUnique)
import HscMain (hscCompileCoreExpr)
import HscTypes (HscEnv,ModGuts(..))
import CoreMonad
    (CoreM, CoreToDo(..),
     getHscEnv, getDynFlags, putMsg, putMsgS)
import BasicTypes (CompilerPhase(..))
import Type (isAlgType, splitTyConApp_maybe)
import TyCon (tyConKind, algTyConRhs, visibleDataCons)
import TyCoRep (Type(..), TyBinder(..))
import TysWiredIn (intDataCon)
import DataCon    (dataConWorkId,dataConOrigArgTys)
import MkCore (mkWildValBinder)
import Outputable
    (cat, ppr, SDoc, showSDocUnsafe,
     ($$), ($+$), hsep, vcat, empty,text,
     (<>), (<+>), nest, int, colon,hcat, comma,
     punctuate, fsep)
import CoreMonad (putMsg, putMsgS)
#endif



import Data.List
import Data.Maybe
import Data.Either
import Data.IORef
import Debug.Trace
import Control.Monad.IO.Class
import Control.Monad

import Foreign.Storable.Generic.Plugin.Internal.Error
import Foreign.Storable.Generic.Plugin.Internal.Compile
import Foreign.Storable.Generic.Plugin.Internal.GroupTypes
import Foreign.Storable.Generic.Plugin.Internal.Helpers
import Foreign.Storable.Generic.Plugin.Internal.Predicates
import Foreign.Storable.Generic.Plugin.Internal.Types



--------------------
-- Grouping types --
--------------------


groupTypes_info :: Flags -> [[Type]] -> CoreM ()
groupTypes_info flags types = do
    let (Flags verb _) = flags
        -- If verbosity is set, do the printing
        print_header txt = case verb of
            None  -> empty
            other ->    text "GStorable instances grouped by field types"
                    $+$ nest 4 txt
                    $+$ text ""
        print_layer layer ix = int ix <> text ":" <+> fsep (punctuate comma $ map ppr layer)
        -- Print groups of types
        printer groups = case groups of
            [] -> return ()
            _  -> putMsg $ print_header (vcat $ zipWith print_layer groups [1..])
    -- Do the printing
    printer types


-- | Order concrete instance dictionaries. A method name alone can
-- introduce a spurious layer for a field belonging to another class.
groupTypes :: Flags -> IORef [[Type]] -> ModGuts -> CoreM ModGuts
groupTypes flags type_order_ref guts = do
    let types = [t | i <- concatMap getIdsBind (mg_binds guts)
                   , isGStorableInstId i || isSpecGStorableInstId i
                   , Just t <- [getGStorableInstType (varType i)]
                   , noFreeVarsOfType t]
        (type_order, _) = calcGroupOrder types
    groupTypes_info flags type_order
    liftIO $ writeIORef type_order_ref type_order
    return guts



------------------------------------------------
-- Grouping and compiling GStorable CoreBinds --
------------------------------------------------

-- | Report CoreBind grouping errors.
grouping_errors :: Flags -> Maybe Error -> CoreM ()
grouping_errors flags m_err = do
   let (Flags verb to_crash) = flags
       crasher m_e = case m_e of
           Nothing -> return ()
           Just _  -> error "Crashing..."
       print_header txt = case verb of
           None  -> empty
           other ->    text "Errors while grouping bindings: "
                    $$ nest 4 txt
       printer m_err = case m_err of
           Nothing  -> return ()
           Just err ->  putMsg $ print_header (pprError verb err)
   printer m_err
   when to_crash $ crasher m_err


-- | Print the information related to found GStorable ids.
foundBinds_info :: Flags -> (Id -> Maybe Type) -> [Id] -> CoreM ()
foundBinds_info flags methodType ids = do
    -- For Pretty printing
    dyn_flags <- getDynFlags
    let (Flags verb _) = flags
        -- If verbosity is set, do the printing
        print_header txt = case verb of
            None  -> empty
            other ->    text "The following bindings are to be optimised:"
                    $+$ nest 4 txt
        print_binding id = ppr id
        -- Print groups of types
        printer the_groups = case the_groups of
            [] -> return ()
            _  -> putMsg $ print_header $ vcat (map print_group the_groups)
        -- Use eqType for maybes
        eqType_maybe (Just t1) (Just t2) = t1 `eqType` t2
        eqType_maybe _         _         = False
        -- group and sort the bindings
        grouped = groupBy (\i1 i2 -> methodType i1 `eqType_maybe` methodType i2 ) ids
        sorting = sortBy (\i1 i2 -> varName i1 `compare` varName i2)
        sorted  = map sorting grouped
        -- print groups of bindings
        print_group the_group = case the_group of
            [] -> empty
            (h:_) -> case methodType h of
                Just gtype ->     ppr  gtype
                              $+$ (fsep $ punctuate comma (map print_binding the_group))
                Nothing    -> text "Could not get the type of a binding:"
                              $+$ nest 4 (ppr h <+> text "::" <+> ppr (varType h))
    -- Print the ids
    printer sorted

-- | Do the optimisation for GStorable bindings.
gstorableSubstitution :: Flags          -- ^ Verbosity and ToCrash options.
                      -> IORef [[Type]] -- ^ Reference to grouped types.
                      -> ModGuts        -- ^ Information about compiled module.
                      -> CoreM ModGuts  -- ^ Information about compiled module, with GStorable optimisations.
gstorableSubstitution flags type_order_ref guts = do
    type_hierarchy <- liftIO $ readIORef type_order_ref
    let binds  = mg_binds guts
        -- Use the actual dictionary fields. GHC gives a method from
        -- another class with the same spelling the same occurrence name.
        -- A worker cast directly to IO also gets its type from this slot.
        members = mkVarEnv
            [(i, t) | (dict, rhs) <- flattenBinds binds
                    , Just t <- [getGStorableInstType (varType dict)]
                    , noFreeVarsOfType t
                    , arg <- snd (collectArgs (untick rhs))
                    , Var i <- [uncast (untick arg)]]
        uncast (Cast e _) = uncast (untick e)
        uncast e = e
        untick = stripTicksTopE (const True)
        methodType = lookupVarEnv members

        -- GHC can float a worker for the imported type out of a newtype
        -- cast after ordering. Leave it among the helpers for replaceIds
        -- to expand when compiling the local wrapper.
        types = concat type_hierarchy
        candidate i = isGStorableMethodId i && maybe False (`elemType` types) (methodType i)
        -- Only schedule standalone methods. Recursive field methods
        -- remain in scope as helpers for the instances that use them.
        predicate b = isNonRecBind b && toIsBind candidate b
        (nonrecs,rest) = partition predicate binds
        -- Group the gstorables by nestedness
        (grouped_binds, m_err_group) = groupBindsBy methodType type_hierarchy nonrecs

    foundBinds_info flags methodType $ concatMap getIdsBind $ concat grouped_binds
    grouping_errors flags m_err_group
    let recursive = [i | Rec pairs <- rest, (i, _) <- pairs, candidate i]
    compiled <- compileGroupsWithRoots recursive flags grouped_binds rest

    -- Keep GHC's top-level scope intact. A method that could not be
    -- simplified can still refer to local helpers defined before it.
    let replacements = mkVarEnv [(i, (i, rhs)) | NonRec i rhs <- compiled]
        replace pair@(i, _) = fromMaybe pair (lookupVarEnv replacements i)
        install (NonRec i rhs) = uncurry NonRec (replace (i, rhs))
        install (Rec pairs) = Rec (map replace pairs)
    return guts {mg_binds = map install binds}
