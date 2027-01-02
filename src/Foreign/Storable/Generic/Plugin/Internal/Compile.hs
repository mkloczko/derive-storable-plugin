{-|
Module      : Foreign.Storable.Generic.Plugin.Internal.Compile
Copyright   : (c) Mateusz Kłoczko, 2016
License     : MIT
Maintainer  : mateusz.p.kloczko@gmail.com
Stability   : experimental
Portability : GHC-only

The core of compile and substitute optimisations.

-}
{-# LANGUAGE CPP, PatternSynonyms #-}
module Foreign.Storable.Generic.Plugin.Internal.Compile
    (
    -- Compilation
      compileExpr
    , tryCompileExpr
    -- Int substitution
    , intToExpr
    , intSubstitution
    -- Offset substitution
    , offsetSubstitution
    , offsetSubstitutionTree
    , OffsetScope(..)
    , getScopeId
    , getScopeExpr
    , intListExpr
    , exprToIntList
    , isLitOrGlobal
    , inScopeAll
    , isIndexer
    , isLayoutCall
    , caseExprIndex
    , indexInputs
    -- GStorable compilation-substitution
    , compileGStorableBind
    , lintBind
    , replaceIdsBind
    , compileGroups
    , compileGroupsWithRoots
    )

where

import Prelude hiding ((<>))

#if MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
#if MIN_VERSION_GLASGOW_HASKELL(9,2,0,0)
import GHC.Types.Tickish (GenTickish(ProfNote, HpcTick), tickishCounts)
#else
import GHC.Core (Tickish(ProfNote, HpcTick))
import GHC.Plugins (tickishCounts)
#endif
import GHC.Types.CostCentre (CostCentre(NormalCC, cc_mod, cc_name))
import GHC.Plugins (fsLit, collectArgsTicks, stripTicksTopE, stripTicksE, stripTicksT, exprOkForSpeculation)
import GHC.Plugins (bindersOfBinds, flattenBinds, mkVarEnv, lookupVarEnv, extendVarSet,
                    transCloVarSet, nonDetEltsUniqSet)
import GHC.Plugins (collectArgs, exprType, nameModule_maybe, moduleName, moduleNameString,
                     VarSet, isEmptyVarSet, emptyVarSet, unionVarSet, unionVarSets, elemVarSet, mkVarSet, intersectsVarSet)
import GHC.Plugins (localiseId, setIdNotExported, mkEmptySubst, mkInScopeSet, exprFreeVars, extendVarSetList, substExpr)
import GHC.Core.Opt.OccurAnal (occurAnalyseExpr)
import GHC.Core (Bind(..),Expr(..), CoreExpr, CoreBind, CoreProgram, Alt(..), AltCon(..), isId, Unfolding(..))
import GHC.Types.Literal (Literal(..))
import GHC.Builtin.PrimOps (PrimOp(IntSubOp))
import GHC.Types.Id      (isPrimOpId_maybe, isDataConWorkId, isLocalId, isGlobalId, setIdInfo, Id)
import GHC.Types.Id.Info (IdInfo(..), vanillaIdInfo, setUnfoldingInfo, unfoldingInfo)
import GHC.Types.Var             (Var(..))
import GHC.Types.Name            (getOccName,mkOccName,getSrcSpan)
import GHC.Types.Name.Occurrence (OccName(..), occNameString)
import qualified GHC.Types.Name as N (varName)
import GHC.Types.SrcLoc (noSrcSpan,SrcSpan)
import GHC.Types.Unique (getUnique)
import GHC.Driver.Main (hscCompileCoreExpr)
#if MIN_VERSION_GLASGOW_HASKELL(9,2,0,0)
import GHC.Data.Bag (bagToList)
import GHC.Driver.Env.Types (HscEnv)
import GHC.Unit.Module.ModGuts (ModGuts(..))
#else
import GHC.Driver.Types (HscEnv,ModGuts(..))
#endif
import GHC.Core.Opt.Monad (CoreM,getHscEnv,getDynFlags)
#if MIN_VERSION_GLASGOW_HASKELL(9,6,0,0)
import GHC.Core.Opt.Pipeline.Types (CoreToDo(..))
#else
import GHC.Core.Opt.Monad (CoreToDo(..))
#endif
import GHC.Core.Lint (lintExpr)
import GHC.Types.Basic (CompilerPhase(..), Boxity(..))
import GHC.Core.Type
import GHC.Core.TyCon (TyCon, algTyConRhs, visibleDataCons)
import GHC.Builtin.Types
import GHC.Core.DataCon    (dataConWorkId,dataConOrigArgTys)
import GHC.Core.Make       (mkWildValBinder)
import GHC.Utils.Outputable (cat, ppr, SDoc, showSDocUnsafe)
import GHC.Utils.Outputable (Outputable(..),($$), ($+$), vcat, empty,text, (<>), (<+>), nest, int, comma)
import GHC.Core.Opt.Monad (putMsg, putMsgS)
import GHC.Builtin.Names  (buildIdKey, augmentIdKey)
import GHC.Builtin.Types.Prim (addrPrimTyCon, intPrimTy, intPrimTyCon)
#elif MIN_VERSION_GLASGOW_HASKELL(8,2,1,0)
import CostCentre (CostCentre(NormalCC, cc_mod, cc_name))
import CoreSyn (Tickish(ProfNote, HpcTick))
import GhcPlugins (fsLit, collectArgsTicks, stripTicksTopE, stripTicksE, stripTicksT, tickishCounts, exprOkForSpeculation)
import GhcPlugins (bindersOfBinds, flattenBinds, mkVarEnv, lookupVarEnv, extendVarSet,
                    transCloVarSet, nonDetEltsUniqSet)
import GhcPlugins (collectArgs, exprType, nameModule_maybe, moduleName, moduleNameString,
                     VarSet, isEmptyVarSet, emptyVarSet, unionVarSet, unionVarSets, elemVarSet, mkVarSet, intersectsVarSet)
import GhcPlugins (localiseId, setIdNotExported, mkEmptySubst, mkInScopeSet, exprFreeVars, extendVarSetList, substExpr)
import OccurAnal (occurAnalyseExpr)
import CoreSyn (Bind(..),Expr(..), CoreExpr, CoreBind, CoreProgram, Alt, AltCon(..), isId, Unfolding(..))
import Literal (Literal(..))
import PrimOp (PrimOp(IntSubOp))
import Id  (isPrimOpId_maybe, isDataConWorkId, isLocalId, isGlobalId, setIdInfo, Id)
import IdInfo (IdInfo(..), vanillaIdInfo, setUnfoldingInfo)
import Var (Var(..))
import Name (getOccName,mkOccName,getSrcSpan)
import OccName (OccName(..), occNameString)
import qualified Name as N (varName)
import SrcLoc (noSrcSpan,SrcSpan)
import Unique (getUnique)
import HscMain (hscCompileCoreExpr)
import HscTypes (HscEnv,ModGuts(..))
import CoreMonad (CoreM,CoreToDo(..), getHscEnv, getDynFlags)
import CoreLint (lintExpr)
import BasicTypes (CompilerPhase(..), Boxity(..))
import Type (isAlgType, splitTyConApp_maybe)
import TyCon (TyCon, algTyConRhs, visibleDataCons)
import TysWiredIn
import DataCon    (dataConWorkId,dataConOrigArgTys)
import MkCore (mkWildValBinder)
import Outputable (cat, ppr, SDoc, showSDocUnsafe)
import Outputable (Outputable(..),($$), ($+$), vcat, empty,text, (<>), (<+>), nest, int, comma)
import CoreMonad (putMsg, putMsgS)
import PrelNames (buildIdKey, augmentIdKey)
import TysPrim (addrPrimTyCon, intPrimTy, intPrimTyCon)
#endif



-- Used to get to compiled values
import GHCi.RemoteTypes


#if MIN_VERSION_GLASGOW_HASKELL(9,6,0,0)
import GHC.Types.Var (TyVarBinder(..), VarBndr(..))
import GHC.Core.TyCo.Rep (Type(..), scaledThing)
import GHC.Types.Var
import GHC.Driver.Config.Core.Lint (initLintConfig)
#define Many ManyTy
#elif MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
import GHC.Types.Var (TyVarBinder(..), VarBndr(..))
import GHC.Core.TyCo.Rep (Type(..), TyBinder(..), TyCoBinder(..),scaledThing)
import GHC.Types.Var
#elif MIN_VERSION_GLASGOW_HASKELL(8,8,1,0)
import Var (TyVarBinder(..), VarBndr(..))
import TyCoRep (Type(..), TyBinder(..), TyCoBinder(..))
import Var
#elif MIN_VERSION_GLASGOW_HASKELL(8,2,1,0)
import Var (TyVarBndr(..), TyVarBinder)
import TyCoRep (Type(..), TyBinder(..))
import Var
#endif

#if   MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
import GHC.Types.Literal (LitNumType(..))
#elif MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
import Literal (LitNumType(..))
#endif

-- Management of Core.
-- import Prelude hiding ((<>))
-- import CoreSyn (Bind(..),Expr(..), CoreExpr, CoreBind, CoreProgram, Alt, AltCon(..), isId, Unfolding(..))
-- import Literal (Literal(..))
-- #if MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
-- import Literal (LitNumType(..))
-- #endif
-- import Id  (isLocalId, isGlobalId,setIdInfo,Id)
-- import IdInfo (IdInfo(..))
-- import Var (Var(..), idInfo)
-- import Name (getOccName,mkOccName, getSrcSpan)
-- import OccName (OccName(..), occNameString)
-- import qualified Name as N (varName, tvName, tcClsName)
-- import SrcLoc (noSrcSpan, SrcSpan)
-- import Unique (getUnique)
-- -- Compilation pipeline stuff
-- import HscMain (hscCompileCoreExpr)
-- import HscTypes (HscEnv,ModGuts(..))
-- import CoreMonad (CoreM,CoreToDo(..), getHscEnv, getDynFlags)
-- import CoreLint (lintExpr)
-- import BasicTypes (CompilerPhase(..))
-- -- Haskell types
-- import Type (isAlgType, splitTyConApp_maybe)
-- import TyCon (tyConName, algTyConRhs, visibleDataCons)
-- import TyCoRep (Type(..), TyBinder(..), TyLit(..))
-- import TysWiredIn
-- import TysPrim (intPrimTy)
-- import DataCon    (dataConWorkId,dataConOrigArgTys)


import Unsafe.Coerce

import Data.List
#if !MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
import Data.Int (Int32)
#endif
import Data.Maybe
#if MIN_VERSION_GLASGOW_HASKELL(9,2,0,0)
import GHC.Core.Map.Expr (emptyCoreMap, extendCoreMap, lookupCoreMap)
#elif MIN_VERSION_GLASGOW_HASKELL(9,0,0,0)
import GHC.Core.Map (emptyCoreMap, extendCoreMap, lookupCoreMap)
#elif MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
import CoreMap (emptyCoreMap, extendCoreMap, lookupCoreMap)
#else
import TrieMap (emptyCoreMap, extendCoreMap, lookupCoreMap)
#endif
import Data.Either
import Data.IORef
import Debug.Trace
import Control.Monad.IO.Class
import Control.Monad
import Control.Applicative hiding (empty)

import Control.Exception

import Foreign.Storable.Generic.Plugin.Internal.Helpers
import Foreign.Storable.Generic.Plugin.Internal.Error
import Foreign.Storable.Generic.Plugin.Internal.Predicates
import Foreign.Storable.Generic.Plugin.Internal.Types

#if MIN_VERSION_GLASGOW_HASKELL(9,6,0,0)
-- See 778c6adca2c995cd8a1b84394d4d5ca26b915dac
type TyBinder = PiTyBinder
type TyCoVarBinder = ForAllTyBinder
#endif

#if !MIN_VERSION_GLASGOW_HASKELL(9,2,0,0)
-- Before GHC 9.2, case alternatives were tuples.
pattern Alt :: AltCon -> [b] -> Expr b -> Alt b
pattern Alt con bs rhs = (con, bs, rhs)
{-# COMPLETE Alt #-}
#endif

---------------------
-- compile helpers --
---------------------

-- | Compile an expression.
compileExpr :: HscEnv -> CoreExpr -> SrcSpan -> IO a
compileExpr hsc_env expr src_span = do
#if MIN_VERSION_GLASGOW_HASKELL(9,4,0,0)
    (foreign_hval, _, _) <-
#else
    foreign_hval <-
#endif
      liftIO $ hscCompileCoreExpr hsc_env src_span expr
    hval         <- liftIO $ withForeignRef foreign_hval localRef
    let val = unsafeCoerce hval :: a
    -- finalizeForeignRef foreign_hval  -- check whether that's the source of the error
    return val

-- | Try to compile an expression. Perhaps return an error.
tryCompileExpr :: Id -> CoreExpr -> CoreM (Either Error a)
tryCompileExpr i e | not (closed e) =
    return $ Left $ CompilationError (NonRec i e) [text "Expression has free local variables"]
tryCompileExpr id core_expr = do
    hsc_env <- getHscEnv
    -- Force interpreted Int results inside the handler, before building Core.
    e_compiled <- liftIO $ try (compileExpr hsc_env core_expr (getSrcSpan id) >>= evaluate)
                    :: CoreM (Either SomeException a)
    case e_compiled of
        Left  se  -> return $ Left $ CompilationError (NonRec id core_expr) [stringToPpr $ show se]
        Right val-> return $ Right val

----------------------
-- Int substitution --
----------------------

-- | A small helper - create an integer literal.
intLiteral :: (Integral a) => a -> CoreExpr
intLiteral = Lit . intLit . fromIntegral

intLit :: Integer -> Literal
#if   MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
intLit i = LitNumber LitNumInt i
#elif MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
intLit i = LitNumber LitNumInt i intPrimTy
#else
intLit = MachInt
#endif

-- | Create an expression of form: \x -> 16
intToExpr :: Type -> Int -> CoreExpr
intToExpr t i = Lam wild $ App fun arg
    where fun = Var $ dataConWorkId intDataCon
          -- arg = Lit $ MachInt $ fromIntegral i
          arg = intLiteral i
#if MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
          wild= mkWildValBinder Many t
#else
          wild= mkWildValBinder t
#endif

-- | Newtype deriving can cast the whole method. Rebuild the cast
-- around the lambda so the replacement still takes the newtype.
-- Only interpret a closed Int, including any cast on the result.
intSubstitution :: CoreBind -> CoreM (Either Error CoreBind)
intSubstitution b@(NonRec i rhs) = go (NonRec i) rhs
  where
    go rebuild (Lam x e) = go (rebuild . Lam x) e
    go rebuild (Tick t e) = go (rebuild . Tick t) e
    go rebuild body | returns intTyCon body = do
        result <- tryCompileExpr i body
        return $ case result of
            Right n -> Right (rebuild (boxedInt n))
            Left (CompilationError _ err) -> Left (CompilationError b err)
            Left err -> Left err
    go rebuild (Cast e co) = go (rebuild . (`Cast` co)) e
    go _ _ = return $ Left $ CompilationNotSupported b
intSubstitution b = return $ Left $ CompilationNotSupported b

-----------------------
-- peek substitution --
-----------------------

-- | Try to substitute the offsets.
offsetSubstitution :: CoreBind -> CoreM (Either Error CoreBind)
offsetSubstitution b@(Rec _) = return $ Left $ CompilationNotSupported b
offsetSubstitution b@(NonRec id expr) = do
    e_subs <- offsetSubstitutionTree [] expr
    let ne_subs = case e_subs of
             -- Add the text from other error.
             Left (OtherError sdoc)
                 -> Left $ CompilationError b [sdoc]
             -- Add the information about uncompiled expr.
             Left err@(CompilationError _ _)
                 -> Left $ CompilationError b [pprError Some err]
             a   -> a

    return $ NonRec id <$> ne_subs


-- | Scoped variables for optimising offsets.
data OffsetScope = IntList Id CoreExpr
                 | IntPrimVal Id CoreExpr
                 | IndexLoop Id CoreExpr
                 | IndexString Id CoreExpr
                 | IndexSelector Id CoreExpr

-- | Get 'Id' from 'OffsetScope'
getScopeId   :: OffsetScope -> Id
getScopeId (IntList      id _) = id
getScopeId (IntPrimVal   id _) = id
getScopeId (IndexLoop    id _) = id
getScopeId (IndexString  id _) = id
getScopeId (IndexSelector id _) = id

-- | Get 'CoreExpr' from 'OffsetScope'
getScopeExpr :: OffsetScope -> CoreExpr
getScopeExpr (IntList      _ expr) = expr
getScopeExpr (IntPrimVal   _ expr) = expr
getScopeExpr (IndexLoop    _ expr) = expr
getScopeExpr (IndexString  _ expr) = expr
getScopeExpr (IndexSelector _ expr) = expr

instance Outputable OffsetScope where
    ppr entry = ppr i <+> ppr (getUnique i) <+> comma <+> ppr (getScopeExpr entry)
      where i = getScopeId entry

#if !MIN_VERSION_GLASGOW_HASKELL(9,2,0,0)
    pprPrec _ el = ppr el
#endif

-- | Create a list expression from Haskell list.
intListExpr :: [Int] -> CoreExpr
intListExpr list = intListExpr' (reverse list) empty_list
    where empty_list = App ( Var $ dataConWorkId nilDataCon) (Type intTy)

intListExpr' :: [Int] -> CoreExpr -> CoreExpr
intListExpr'  []    acc = acc
intListExpr' (l:ls) acc = intListExpr' ls $ App int_cons acc
    where int_t_cons = App (Var $ dataConWorkId consDataCon) (Type intTy)
          int_val    = App (Var $ dataConWorkId intDataCon ) (intLiteral l)
          int_cons   = App int_t_cons int_val

-- | Compile expression to list and then write it back to core expr.
exprToIntList :: Id -> CoreExpr -> CoreM (Either Error OffsetScope)
exprToIntList id core_expr = do
    int_list <- tryCompileExpr id core_expr
    let new_expr = intListExpr <$> int_list
    return $ IntList id <$> new_expr

-- | Create a int prim expression.
intPrimValExpr :: Int -> CoreExpr
intPrimValExpr i = intLiteral i

-- | Compile expression to int prim and then write it back to core expr.
exprToIntVal :: Id -> CoreExpr -> CoreM (Either Error OffsetScope)
exprToIntVal id core_expr = do
    int_val <- tryCompileExpr id core_expr
    let new_expr = intPrimValExpr <$> int_val
    return $ IntPrimVal id <$> new_expr

-- | Return the expression if it's a literal or global.
isLitOrGlobal :: CoreExpr -> Maybe CoreExpr
-- Whether it is a literal.
isLitOrGlobal e@(Lit _) = Just e
-- Whether it is a global id:
isLitOrGlobal e@(Var id)
    | isGlobalId id
    = Just e
isLitOrGlobal _ = Nothing

-- | Look up a previously resolved offset list or unboxed index operand.
inScopeAll :: [OffsetScope] -> CoreExpr -> Maybe CoreExpr
inScopeAll scope e = case lookupScope scope e of
    Just IndexLoop{} -> Nothing
    Just IndexString{} -> Nothing
    Just IndexSelector{} -> Nothing
    item -> getScopeExpr <$> item

lookupScope :: [OffsetScope] -> CoreExpr -> Maybe OffsetScope
lookupScope scope (Var i) = find (matches . getScopeId) scope
  where
    matches v = v == i && getOccName (varName v) == getOccName (varName i)
lookupScope _ _ = Nothing


-- | Both the boxed (!!) and its worker occur in optimised Core.
-- Newer versions of base pass a call stack too.
isIndexer :: Id -> Bool
isIndexer = listFunction ["!!", "$w!!"]

listFunction :: [String] -> Id -> Bool
listFunction names i = any (\m -> fromModule m names i) ["GHC.List", "GHC.Internal.List"]

-- Only recognise the layout helpers from derive-storable. In particular,
-- an ordinary list called "offsets" need not even contain Ints.
fromModule :: String -> [String] -> Id -> Bool
fromModule modName names i =
    occNameString (getOccName (varName i)) `elem` names &&
    fmap (moduleNameString . moduleName) (nameModule_maybe (varName i))
        == Just modName

isLayoutHelper :: [String] -> Id -> Bool
isLayoutHelper = fromModule "Foreign.Storable.Generic.Tools"

-- Look through source and cost-centre annotations for matching. Keep the original
-- Core for evaluation and fallback. Counting ticks are never floated.
untick :: CoreExpr -> CoreExpr
untick = stripTicksTopE (not . tickishCounts)

-- GHC can float a layout out before inlining the last field method.
isLayoutCall :: CoreExpr -> Bool
isLayoutCall = layoutCall ["calcOffsets", "calcSize", "calcAlignment", "$wcalcSize", "$wcalcAlignment"]

isOffsets :: CoreExpr -> Bool
isOffsets = layoutCall ["calcOffsets"]

layoutCall :: [String] -> CoreExpr -> Bool
layoutCall names e
    -- The simplifier can float the worker for zip around calcOffsets.
    | Let _ body <- untick e = layoutCall names body
    | App fun _ <- untick e, Var f <- untick fun = isLayoutHelper names f
    | otherwise = False

offsetList :: [OffsetScope] -> CoreExpr -> CoreExpr
offsetList scope e
    | Just (IntList _ list) <- lookupScope scope (untick e) = list
    | otherwise = e

-- A partial application of (!!) can end in the list itself. An
-- oversaturated one can apply a selected reader to a pointer and an
-- Int offset. Locate the first list argument after the optional stack.
listArgument :: CoreExpr -> Bool
listArgument (Type _) = False
listArgument (Coercion _) = False
listArgument e = case splitTyConApp_maybe (exprType e) of
    Just (tc, [_]) -> tc == listTyCon
    _ -> False

-- See Note [Offset substitution]. replaceIds brings a floated loop back
-- into the expression as a local recursive binding.
indexer :: CoreExpr -> Maybe Id
indexer f = case collectArgs (stripTicksE (not . tickishCounts) f) of
    (Var i, args) | isIndexer i, not (any listArgument args) -> Just i
    (Let (Rec [(loop, body)]) (Var result), [])
        | loop == result, indexLoop indexError loop body -> Just loop
    _ -> Nothing

-- The empty-list error may have floated out of an indexing loop.
-- Recognise the recursion alone when protecting a dynamic index, but
-- require the exact error path as well before evaluating a lookup.
indexLoop :: (Id -> CoreExpr -> Bool) -> Id -> CoreExpr -> Bool
indexLoop onNil loop (Lam xs (Lam ix (Case (Var arg) _ _ alts)))
    | xs == arg
    , [Alt (DataAlt nil) [] onEmpty, Alt (DataAlt cons) [y, ys] step] <- alts
    , nil == nilDataCon, cons == consDataCon
    = onNil ix onEmpty && indexStep loop ix y ys step
indexLoop _ _ _ = False

-- Some versions of base apply a lambda that discards the index.
-- A traversal with another (!!) in its fallback also mentions tooLarge.
-- Only accept the error call itself.
indexError :: Id -> CoreExpr -> Bool
indexError ix (App (Lam _ e) (Var i)) | i == ix = indexError ix e
indexError _ e = case collectArgs e of
    (Var f, _) -> listFunction ["tooLarge", "$wtooLarge"] f
    _ -> False

-- Merely mentioning the head, tail and index also matches user-defined
-- traversals. (!!) returns the head at zero and decrements on the tail.
indexStep :: Id -> Id -> Id -> Id -> CoreExpr -> Bool
indexStep loop ix y ys e
    | Case (Var arg) _ _ [Alt (DataAlt box) [raw] body] <- e
    , arg == ix, box == intDataCon = step raw body
    | otherwise = step ix e
  where
    step i (Case (Var v) b _ [Alt DEFAULT [] recurse, Alt (LitAlt n) [] (Var r)])
        | v == i, n == intLit 0, r == y
        , App (App (Var self) (Var rest)) arg <- recurse, self == loop, rest == ys
        , App (App (Var sub) (Var j)) (Lit one) <- unbox arg
        , Just IntSubOp <- isPrimOpId_maybe sub
        = (j == i || j == b) && one == intLit 1
    step _ _ = False

    unbox (App (Var box) x) | box == dataConWorkId intDataCon = x
    unbox x = x

closed :: CoreExpr -> Bool
closed = isEmptyVarSet . exprFreeVars

-- Expand type synonyms such as Alignment before checking the result.
returns :: TyCon -> CoreExpr -> Bool
returns _ Type{} = False
returns _ Coercion{} = False
returns tc e = case splitTyConApp_maybe (exprType e) of
    Just (t, []) -> tc == t
    _ -> False

-- | Rebuild a closed, boxed Int lookup. Keep all original arguments,
-- including the call stack if present. Substitute known index operands.
caseExprIndex :: [OffsetScope] -> CoreExpr -> Maybe CoreExpr
caseExprIndex scope e = do
    parts <- lookupParts scope e
    snd <$> offsetLookup scope parts

-- An inlined indexing loop may still be a join point. Match its call
-- inside the letrec and keep the jump saturated and in tail position.
type LookupParts = (Id, CoreExpr, CoreExpr, CoreExpr -> CoreExpr)

lookupParts :: [OffsetScope] -> CoreExpr -> Maybe LookupParts
lookupParts scope (Let b@(Rec [_]) call) = lookupParts (loopScope b scope) (untick call)
lookupParts scope (App fun ix)
    | App f offsets <- untick fun
    , let wrap = case lookupScope scope (untick f) of
              Just (IndexLoop v rhs) -> Let (Rec [(v, rhs)])
              _ -> id
    , listArgument offsets
    , Just i <- indexer (wrap f)
    , let list = offsetList scope offsets
    = Just (i, list, ix, wrap . App (App f list))
lookupParts _ _ = Nothing

offsetLookup :: [OffsetScope] -> LookupParts -> Maybe (Id, CoreExpr)
offsetLookup scope (i, list, ix, rebuild) = do
    -- Recognise the lookup before checking its list. Even if a tick
    -- hides calcOffsets, descending into its index could force it.
    guard (isOffsets list)
    let index = indexOperand scope ix
        raw = rebuild index
        -- A profiled inlined (!!) loop can refer to locally bound
        -- string literals in its error call stack. Close the copy
        -- given to the interpreter without changing the runtime scope.
        free = exprFreeVars raw
        call = foldr Let raw [NonRec v l | IndexString v l <- scope, v `elemVarSet` free]
    -- Reject an opaque index before forcing the expanded call to scan
    -- its free variables. It can refer to a large shared calculation.
    guard (exprOkForSpeculation index || (profiledIndex index && not (hasCoverage list)))
    guard (stableIndex index)
    guard (closed call && returns intTyCon call)
    return (i, call)

-- Speculation only tells us it is safe to evaluate an expression.
-- Even a closed, already evaluated Int can depend on the address of a
-- string in the executable. Check the index independently of the
-- indexer's error call stack, which can legitimately contain strings.
-- Local operands have their definitions in the closed expression.
-- Only trust imported values that are known constants or count helpers.
stableIndex :: CoreExpr -> Bool
stableIndex e@Lit{} = not (returns addrPrimTyCon e)
stableIndex e@(Var i)
    | returns addrPrimTyCon e = False
    | isLocalId i || isDataConWorkId i || isJust (isPrimOpId_maybe i) = True
    | fromModule "Foreign.Storable.Generic.Tools.TypeFuns"
        ["noFields", "$wnoFields", "sumArity", "$wsumArity"] i = True
#if !MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
    | fromModule "GHC.Integer.Type" ["wordToInteger", "integerToInt"] i ||
        fromModule "GHC.Natural" ["underflowError"] i = True
#endif
    | CoreUnfolding{uf_tmpl = tmpl} <- unfoldingInfo (idInfo i)
    , App (Var box) (Lit _) <- untick tmpl = box == dataConWorkId intDataCon
    | otherwise = False
stableIndex (App a b) = stableIndex a && stableIndex b
stableIndex (Let b e) = all stableIndex (getExprsBind b) && stableIndex e
stableIndex (Case e _ _ alts) =
    stableIndex e && and [stableIndex rhs | Alt _ _ rhs <- alts]
stableIndex (Lam _ e) = stableIndex e
stableIndex (Cast e _) = stableIndex e
stableIndex (Tick _ e) = stableIndex e
stableIndex _ = True

-- A shared index can depend on an already unboxed field count.
indexOperand :: [OffsetScope] -> CoreExpr -> CoreExpr
indexOperand scope = operand
  where
    operand (App a b) = App (operand a) (operand b)
    operand (Tick t x) = Tick t (operand x)
    operand x = fromMaybe x (inScopeAll scope x)

-- A floated list loop can enclose a case or another lookup. Keep its
-- binding available to close just the saturated call for evaluation.
loopScope :: CoreBind -> [OffsetScope] -> [OffsetScope]
loopScope (Rec [(i, rhs)]) scope
    | indexLoop (\_ _ -> True) i (stripTicksE (const True) rhs) = IndexLoop i rhs : scope
loopScope _ scope = scope

intOperand :: CoreExpr -> Bool
intOperand e = returns intTyCon e || returns intPrimTyCon e

-- Older simplifiers can float a comparison on an index separately
-- from both the index and its use.
indexDependency :: CoreExpr -> Bool
indexDependency e = intOperand e || returns boolTyCon e

-- | Collect possible inputs to a list index, including local bindings.
-- GHC 8.2 and 8.4 leave some field counts as boxed Ints. Only consider
-- unboxings whose results are actually used as indices in offset lookups.
indexInputs :: [OffsetScope] -> CoreExpr -> VarSet
indexInputs scope = fst . indexInfo scope

selector :: [OffsetScope] -> CoreExpr -> Bool
selector scope = snd . indexInfo scope

-- Case-of-case can turn a conditional index into a choice between
-- lookups, possibly followed by unboxing the selected offset. If the
-- index is the same in every branch, the condition only selects a
-- list. An offset used in that condition can still be folded. If only
-- some branches perform a lookup, the condition can be its index guard.
choosesIndex :: [OffsetScope] -> VarSet -> [Alt Id] -> Bool
choosesIndex scope inputs alts@(_:_:_) = case map lookupBranch alts of
    Just (ix, table, local) : rest ->
        let first = extendCoreMap emptyCoreMap ix ()
            differs (i, t, bound) = bound || t /= table || isNothing (lookupCoreMap first i)
        in local || any (maybe True differs) rest
    rest -> any isJust rest
  where
    lookupBranch (Alt _ xs rhs) = do
        (ix, nested) <- lookupResult (stripTicksE (const True) rhs)
        -- Alternatives may reuse uniques for distinct binders.
        let (key, table) = fromMaybe (ix, Nothing) (tableIndex ix)
        return (key, table, nested || dependsOn xs ix)

    dependsOn xs ix = any (`elemVarSet` free) xs
      where free = exprFreeVars ix

    -- Compare only the bindings needed by the index. A branch can
    -- unpack a tag just to build the list. Retain an earlier lookup
    -- as well, since it can have a different index of its own.
    lookupResult e
        | Just (_, _, ix, _) <- lookupParts scope e = Just (literal ix, False)
    -- A join point can take the chosen index into a shared lookup.
    lookupResult (App f ix)
        | Just IndexSelector{} <- lookupScope scope f, intOperand ix = Just (literal ix, False)
    lookupResult (Cast e _) = lookupResult e
    lookupResult (Let b e) = do
        (ix, nested) <- lookupResult e
        let key | dependsOn (bindersOfBinds [b]) ix = Let b ix
                | otherwise = ix
        return (key, nested)
    lookupResult (Case e b _ [Alt c xs rhs])
        | Just (ix, nested) <- lookupResult rhs =
            let key | dependsOn (b : xs) ix || isJust (lookupResult e) =
                        Case e b (exprType ix) [Alt c xs ix]
                    | otherwise = ix
            in Just (key, nested)
    lookupResult (Case e b _ branches) = do
        (ix, nested) <- lookupResult e
        -- An inlined indexing loop can be behind a sign check. The
        -- first operands can agree while the result supplies a
        -- different index in each branch.
        let used (Alt _ xs _) = any (`elemVarSet` inputs) (b : xs)
        return (ix, nested || any used branches)
    lookupResult _ = Nothing

    -- In xs !! (table !! i), GHC can float out separate copies of
    -- an identical literal table. Compare the entries and the index,
    -- keeping the call stacks on the original lookups. The worker
    -- version unboxes the inner result first.
    tableIndex (Case e _ _ [Alt (DataAlt box) [x] (Var v)])
        | box == intDataCon, x == v = tableIndex e
    tableIndex (Case e b _ [Alt c xs rhs]) = do
        (ix, t) <- tableIndex rhs
        return (Case e b (exprType ix) [Alt c xs ix], t)
    tableIndex (Let b e) = do
        (ix, t) <- tableIndex e
        return (Let b ix, t)
    tableIndex e = do
        (i, xs, ix, _) <- lookupParts scope e
        guard (isIndexer i)
        ns <- entries emptyVarSet xs
        return (literal ix, Just ns)

    entries seen (Var i)
        | not (i `elemVarSet` seen)
        , CoreUnfolding{uf_tmpl = e} <- unfoldingInfo (idInfo i)
        = entries (extendVarSet seen i) (stripTicksE (const True) e)
    entries seen xs = case collectArgs xs of
        (Var nil, [Type _]) | nil == dataConWorkId nilDataCon -> Just []
        (Var cons, [Type _, x, rest])
            | cons == dataConWorkId consDataCon
            , App (Var box) (Lit n) <- literal x
            , box == dataConWorkId intDataCon -> (n :) <$> entries seen rest
        _ -> Nothing

    -- Separate branches can refer to distinct floated copies of I# n.
    literal (Var i)
        | CoreUnfolding{uf_tmpl = e} <- unfoldingInfo (idInfo i)
        , arg@(App (Var box) (Lit _)) <- stripTicksE (const True) e
        , box == dataConWorkId intDataCon = arg
    literal e = e
choosesIndex _ _ _ = False

-- A tag read from memory is already a runtime value. Its address and
-- the state token sequencing earlier reads are not index calculations.
-- Other IO actions, including evaluate, can compute the index itself.
readsFromAddress :: CoreExpr -> Bool
readsFromAddress e
    | (Var f, _, _) <- collectArgsTicks (const True) e, isJust (isPrimOpId_maybe f)
    = let name = occNameString (getOccName (varName f))
      in "read" `isPrefixOf` name && "OffAddr#" `isSuffixOf` name
    | otherwise = False

-- Collect both the index dependencies and whether the expression is a
-- selector in one traversal. A lambda can be a selector if its argument
-- is used as an index. Rescanning its body to decide this at every let
-- or application would visit nested functions exponentially often.
indexInfo :: [OffsetScope] -> CoreExpr -> (VarSet, Bool)
indexInfo scope = collect
  where
    inputs = fst . collect
    -- Visit the same list argument as the rewriter. A nested index can
    -- have an argument unboxed outside its own lookup.
    collect e
        | Just (_, list, ix, _) <- lookupParts scope e
        = let uses = exprFreeVars ix
          in (if isOffsets list then uses else uses `unionVarSet` inputs list, False)
    collect e@(Var i) = (emptyVarSet, isIndexer i || local)
      where
        local = case lookupScope scope e of
            Just IndexSelector{} -> True
            Just IndexLoop{} -> True
            _ -> False
    collect (App a b) = (fun `unionVarSet` arg, section)
      where
        (fun, selects) = collect a
        (deps, argumentSelects) = collect b
        arg | intOperand b && selects = exprFreeVars b
            | otherwise = deps
        -- A higher-order helper can receive a selector first and
        -- supply its index in the next argument.
        section = case b of
            Type{} -> selects
            Coercion{} -> selects
            _ | listArgument b -> selects || isJust (indexer a)
              | otherwise -> argumentSelects || (selects && isJust (indexer a))
    collect (Cast e _) = collect e
    collect (Tick _ e) = collect e
    collect (Lam i body) = (uses, section)
      where
        (uses, result) = collect body
        section | not (isId i) || listArgument (Var i) = result
                | otherwise = intOperand (Var i) && i `elemVarSet` uses
    -- Older GHCs can share an index such as count# -# 1# in a let.
    collect (Let (NonRec i rhs) e)
        | isOffsets rhs = indexInfo (IntList i rhs : scope) e
        | otherwise = (unionVarSets [deps, uses, shared], result)
      where
        (deps, section) = collect rhs
        (uses, result) | section = indexInfo (IndexSelector i rhs : scope) e
                       | otherwise = collect e
        shared | i `elemVarSet` uses, indexDependency rhs = exprFreeVars rhs
               | otherwise = emptyVarSet
    collect (Let b e) = (unionVarSets (uses : map inputs (getExprsBind b)), result)
      where (uses, result) = indexInfo (loopScope b scope) e
    -- GHC can float out the negative guard of a shared index and
    -- unbox it again at the actual lookup. Follow the dependency
    -- through the case so the guard cannot force it on its own.
    collect (Case e b _ alts) = (unionVarSets [inputs e, condition, branches], False)
      where
        branches = unionVarSets (map branch alts)
        condition | choosesIndex scope branches alts = exprFreeVars e
                  | otherwise = emptyVarSet
        branch (Alt _ xs rhs)
            | any (`elemVarSet` uses) (b : xs), not (readsFromAddress e) = uses `unionVarSet` exprFreeVars e
            | otherwise = uses
          where uses = inputs rhs
    collect _ = (emptyVarSet, False)

-- A handwritten method can also use calcAlignment to select a field.
-- Restrict payload folds to lists from the instance layouts. Matching
-- modulo binder names also covers copies made by the simplifier.
knownAlignments :: [CoreExpr] -> CoreExpr -> Bool
knownAlignments layouts = known
  where
    known xs = isJust (lookupCoreMap table (stripTicksE (const True) xs))
    table = foldl' record emptyCoreMap (map (stripTicksE (const True)) layouts)
    record m (App a b)
        | Var f <- a, isLayoutHelper ["calcAlignment", "$wcalcAlignment"] f
        = record (extendCoreMap m b ()) b
        | otherwise = record (record m a) b
    record m (Lam _ x) = record m x
    record m (Cast x _) = record m x
    record m (Let b x) = foldl' record m (x : getExprsBind b)
    record m (Case x _ _ alts) = foldl' record (record m x) [rhs | Alt _ _ rhs <- alts]
    record m _ = m

-- Sums need the payload alignment and the number of tags in each
-- subtree. Some compilers expose the Int# workers. Box their results
-- before passing them to the interpreter and put an Int# back in Core.
payloadLayout :: (CoreExpr -> Bool) -> CoreExpr -> Maybe (Id, CoreExpr, Int -> CoreExpr)
#if !MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
-- A profiled specialisation can abstract over the representation's
-- unused parameter p. The old worker has type
-- forall f p. KnownNat (SumArity f) => Int#. Instantiate only p for
-- the interpreter and still require a closed dictionary.
payloadLayout _ e@(App (App (App (Var f) t@(Type _)) (Type _)) dict)
    | fromModule "Foreign.Storable.Generic.Tools.TypeFuns" ["$wsumArity"] f
    , returns intPrimTyCon e
    , let call = App (App (App (Var f) t) (Type intTy)) dict
    , closed call
    = Just (f, App (Var (dataConWorkId intDataCon)) call, intLiteral)
#endif
payloadLayout known e
    | (Var f, args, _) <- collectArgsTicks (not . tickishCounts) e
    , (isLayoutHelper ["calcAlignment", "$wcalcAlignment"] f && any known args) ||
        fromModule "Foreign.Storable.Generic.Tools.TypeFuns" ["sumArity", "$wsumArity"] f
    , closed e
    = case splitTyConApp_maybe (exprType e) of
        Just (tc, [])
            | tc == intTyCon -> Just (f, e, boxedInt)
            | tc == intPrimTyCon ->
                Just (f, App (Var (dataConWorkId intDataCon)) e, intLiteral)
        _ -> Nothing
    | otherwise = Nothing

-- A closed index can still diverge in an untaken branch. Check both the
-- final operand and any expression unboxed to compute it. GHC 8.2 and
-- 8.4 can leave boxed field and constructor counts from KnownNat workers.
safeIndexInput :: CoreExpr -> Bool
#if !MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
-- A lookup can combine several field counts or subtract from a
-- constructor count to select the last entry.
safeIndexInput (Tick t e) | not (tickishCounts t) = safeIndexInput e
safeIndexInput (Case arg _ _ [Alt (DataAlt box) [_] e])
    | box == intDataCon = safeIndexInput arg && safeIndexInput e
safeIndexInput (Case arg _ _ [Alt DEFAULT [] e])
    | countWorker arg = safeIndexInput e
#endif
safeIndexInput e = safeIndex e

#if !MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
countWorker :: CoreExpr -> Bool
countWorker arg
    | (Var f, _) <- collectArgs (untick arg) =
        fromModule "Foreign.Storable.Generic.Tools.TypeFuns" ["$wnoFields", "$wsumArity"] f
    | otherwise = False
#endif

-- Profiling can leave a field or constructor count cost centre
-- on a literal or a boxed subtraction. Keep other ticks, including
-- HPC counters, on the ordinary path.
isCountCentre :: CostCentre -> Bool
isCountCentre cc@NormalCC{} =
    cc_name cc `elem` [fsLit "noFields", fsLit "sumArity"] &&
    moduleNameString (moduleName (cc_mod cc)) == "Foreign.Storable.Generic.Tools.TypeFuns"
isCountCentre _ = False

profiledCount :: CoreExpr -> Maybe CoreExpr
profiledCount e
    | Tick (ProfNote cc _ _) arg <- untick e, isCountCentre cc = Just (untick arg)
    | otherwise = Nothing

hasCoverage :: CoreExpr -> Bool
hasCoverage = not . null . stripTicksT coverage
  where
    coverage HpcTick{} = True
    coverage _ = False

hasCount :: CoreExpr -> Bool
hasCount = not . null . stripTicksT countTick
  where
    countTick (ProfNote cc _ _) = isCountCentre cc
    countTick _ = False

safeIndex :: CoreExpr -> Bool
safeIndex e = exprOkForSpeculation e || profiledIndex e

profiledIndex :: CoreExpr -> Bool
profiledIndex = profiled . untick
  where
    profiled (Case arg _ _ [Alt DEFAULT [] body])
        | Just (Lit _) <- profiledCount arg = safeIndex body
    profiled (Case arg _ _ [Alt (DataAlt box) [_] body])
        | box == intDataCon = profiled (untick arg) && safeIndex body
    profiled arg
        | Just (App (Var box) n) <- profiledCount arg
        , box == dataConWorkId intDataCon = exprOkForSpeculation n
        | otherwise = False

-- GHC 8.2 and 8.4 may inline a sum subtree's KnownNat conversion.
-- Look for the Integer -> Natural -> Int conversion of a literal.
-- It can also occur under a subtraction of two constructor counts.
inlinedArity :: CoreExpr -> Bool
#if !MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
inlinedArity (Tick t e) | not (tickishCounts t) = inlinedArity e
inlinedArity (Case (Lit (LitInteger n _)) _ _ alts)
    | n >= 0, n <= toInteger (maxBound :: Int32)
    , [path] <- [p | Alt (DataAlt box) [_] p <- alts
                   , fromModule "GHC.Integer.Type" ["S#"] (dataConWorkId box)]
    = let body = stripTicksE countTick path
          uses name = any (fromModule "GHC.Integer.Type" [name]) (getIdsExpr body)
      in uses "wordToInteger" && uses "integerToInt" && countExpr body
  where
    countTick (ProfNote cc _ _) = isCountCentre cc
    countTick t = not (tickishCounts t)

    -- Only S# is reachable for a small nonnegative literal. Case-of-case
    -- can move arbitrary index code into that branch, so check the whole
    -- continuation before evaluating it, including any shared operands.
    countExpr (Var i) = isLocalId i || i == dataConWorkId intDataCon ||
        fromModule "GHC.Integer.Type" ["wordToInteger", "integerToInt"] i
    countExpr Lit{} = True
    countExpr Type{} = True
    -- Ask GHC about the complete primitive application. For example,
    -- integer division may be safe when its divisor is a nonzero literal.
    countExpr e@(App a b)
        | (Var i, args) <- collectArgs e, isJust (isPrimOpId_maybe i)
        = exprOkForSpeculation e && all countExpr args
        | otherwise = countExpr a && countExpr b
    countExpr (Let (NonRec _ x) e) = countExpr x && countExpr e
    countExpr (Case (Var i) _ _ []) = fromModule "GHC.Natural" ["underflowError"] i
    countExpr (Case x _ _ alts) = countExpr x && and [countExpr e | Alt _ _ e <- alts]
    countExpr _ = False
-- A sum tag can guard two lookups whose indices become identical
-- after expanding floated field counts. Recognise the boxed arity
-- directly, independently of whether it is still an index input.
inlinedArity (Case arg b _ [Alt DEFAULT [] e])
    | (Var f, _) <- collectArgs arg
    , fromModule "Foreign.Storable.Generic.Tools.TypeFuns" ["$wsumArity"] f
    = case untick e of
        App (Var box) (Var v) -> box == dataConWorkId intDataCon && v == b
        _ -> inlinedArity e
#endif
inlinedArity _ = False

boxedInt :: Int -> CoreExpr
boxedInt = App (Var (dataConWorkId intDataCon)) . intLiteral

{- Note [Offset substitution]
   Inlining the generic methods turns each access into a lookup in the
   result of calcOffsets. Depending on base, (!!) survives as a boxed
   function or worker with or without a call stack, or as a local loop.

   Evaluate the original lookup, so the indexer's implementation and
   any dictionary arguments stay intact. Only closed expressions of type
   Int may be compiled as Int. Keep the case binders in scope and let
   GHC simplify the case of the known constructor.
-}

-- | Substitute the offsets in a tree.
offsetSubstitutionTree :: [OffsetScope] -> CoreExpr -> CoreM (Either Error CoreExpr)
offsetSubstitutionTree initial root = Right <$> rewriteOffsets (const False) id (const (return ())) (return ()) initial root

-- Only the interpreter needs a closed expression. Install edits in the
-- original tree, keeping references to shared top-level definitions.
-- Visit floated helpers in their own bindings, even when GHC has floated
-- an entire lookup or the worker of a method out of the method body.
rewriteOffsets :: (CoreExpr -> Bool) -> (CoreExpr -> CoreExpr) -> (Id -> CoreM ()) -> CoreM ()
               -> [OffsetScope] -> CoreExpr -> CoreM CoreExpr
rewriteOffsets known expand visitHelper changed initial root = go initial root
  where
    -- Scan each helper at its definition. Expanding shared helpers here
    -- would duplicate a whole subtree at each call. Look through ticks
    -- for dependencies, since an HPC tick can hide a dynamic lookup.
    inputs = indexInputs initial (stripTicksE (const True) root)
    covered = hasCoverage root

    go :: [OffsetScope] -> CoreExpr -> CoreM CoreExpr
    go _ e@(Var i) = do
        when (isLocalId i) (visitHelper i)
        pure (fromMaybe e (inScopeAll initial e))
    go scope e
        | Just parts@(_, list, _, _) <- lookupParts scope (expand e) =
            case offsetLookup scope parts of
                Just (i, call) -> foldInt e i call boxedInt
                Nothing | isOffsets (stripTicksTopE (const True) list) -> pure e
                        | otherwise -> visitList scope e
    go scope e@(App a b)
        -- Counting ticks can hide a partially applied (!!).
        -- Keep the argument opaque even when we cannot fold the call.
        | intOperand b, selector scope (stripTicksE (const True) a) = visitList scope e
        | Just (i, call, result) <- payloadLayout known (expand e) = foldInt e i call result
        | otherwise = App <$> go scope a <*> go scope b
    go scope (Cast e c) = (\x -> Cast x c) <$> go scope e
    go scope (Tick t e) = Tick t <$> go scope e
    go scope (Lam b e) = Lam b <$> go scope e
    -- Preserve sharing if a dynamic index still refers to this list.
    go scope (Let b@(NonRec i rhs) e)
        | Lit _ <- rhs, returns addrPrimTyCon rhs = Let b <$> go (IndexString i rhs : scope) e
        | let list = expand rhs, isOffsets list, closed list = Let b <$> go (IntList i list : scope) e
        | otherwise = do
            rhs' <- if isInput i then pure rhs else go scope rhs
            let val = indexOperand scope (expand rhs')
                scope' | selector scope (stripTicksE (const True) rhs') = IndexSelector i rhs' : scope
                       | isInput i, intOperand rhs', closed val
                       = IntPrimVal i val : scope
                       | otherwise = scope
            Let (NonRec i rhs') <$> go scope' e
    go scope (Let b@(Rec pairs) e) = do
        pairs' <- traverse (\(i, rhs) -> (,) i <$> go scope rhs) pairs
        Let (Rec pairs') <$> go (loopScope b scope) e
    go scope (Case scrut b t alts)
#if !MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
        -- GHC can unbox a count directly before the lookup. Only
        -- evaluate the closed count, leaving the index arithmetic
        -- to the same checks as a separately boxed input.
        | [Alt DEFAULT [] body] <- alts, isInput b
        , let arg = expand scrut
        , countWorker arg, returns intPrimTyCon arg, closed arg = do
            value <- exprToIntVal b (App (Var (dataConWorkId intDataCon)) arg)
            case value of
                Left _ -> descend
                Right val -> do
                    changed
                    body' <- go (val : scope) body
                    pure (Case (getScopeExpr val) b t [Alt DEFAULT [] body'])
#endif
        -- The count may already have been evaluated outside the lookup.
        -- Inlining a profiled method can stack its own ticks on
        -- a count. Retain the whole scrutinee and use the literal
        -- only to evaluate the lookup.
        | [Alt DEFAULT [] body] <- alts, isInput b
        , n@(Lit _) <- stripTicksTopE (const True) scrut
        , returns intPrimTyCon n, hasCount scrut, not covered
        = do
            body' <- go (IntPrimVal b n : scope) body
            pure (Case scrut b t [Alt DEFAULT [] body'])
        | [Alt (DataAlt con) [x] rhs] <- alts
        , con == intDataCon
        -- An imported INLINE worker can bind a shared, boxed field
        -- count locally. Substitute it in the evaluator copy only.
        , let arg = indexOperand scope (expand scrut)
        , (isInput x && safeIndexInput arg) || inlinedArity arg
        , closed arg, stableIndex arg
        -- A newly exposed field count could erase coverage on the
        -- literal fields of a handwritten list in this continuation.
        , not (covered && hasCount arg) = do
            value <- exprToIntVal x arg
            case value of
                Left _ -> descend
                Right val -> do
                    changed
                    let boxed = App (Var (dataConWorkId intDataCon)) (getScopeExpr val)
                        rebuild body = Case boxed b t [Alt (DataAlt con) [x] body]
                    rebuild <$> go (val : scope) rhs
        | otherwise = descend
      where
        -- Descending into a rejected index can still force it through
        -- another lookup or a payload alignment inside the scrutinee.
        -- GHC reuses uniques in disjoint alternatives and subexpressions.
        -- An index in one can share the unique of a lookup result in
        -- another. Confirm that there is an index use in this continuation.
        keep = (not (readsFromAddress scrut) && any usesInput alts) || choosesIndex scope inputs alts
        usesInput (Alt _ xs rhs) = any (\i -> isInput i && i `elemVarSet` uses) (b : xs)
          where uses = indexInputs scope (stripTicksE (const True) rhs)
        descend = (\s -> Case s b t) <$> (if keep then pure scrut else go scope scrut)
                                    <*> traverse visit alts
        visit (Alt a xs rhs) = Alt a xs <$> go scope rhs
    go _ e = pure e

    isInput i = i `elemVarSet` inputs

    -- A dynamic tag can select between static offsets. Follow the
    -- partial application, including any alias for (xs !!), and
    -- leave the original index and its ticks untouched.
    visitList scope (Let b e) = Let b <$> visitList scope e
    visitList scope (Tick t e) = Tick t <$> visitList scope e
    visitList scope (App fun ix) = (`App` ix) <$> go scope fun
    visitList _ e = pure e

    -- An index in an untaken branch may be out of bounds. A failed
    -- projection must stay lazy, without losing other successful folds.
    foldInt original i call result = do
        value <- tryCompileExpr i call
        case value of
            Left _ -> pure original
            Right n -> changed >> pure (result n)

-----------------
-- compilation --
-----------------

isOffsetMethod :: Id -> Bool
isOffsetMethod i = isPeekId i || isSpecPeekId i || isChoicePeekId i ||
                   isPokeId i || isSpecPokeId i || isChoicePokeId i

-- | Compile the expression in Core Bind and replace it.
compileGStorableBind :: CoreBind -> CoreM (Either Error CoreBind)
compileGStorableBind core_bind
    -- Substitute gsizeOf
    | (NonRec id expr) <- core_bind
    , isSizeOfId id || isSpecSizeOfId id || isChoiceSizeOfId id
    = intSubstitution core_bind
    -- Substitute galignment
    | (NonRec id expr) <- core_bind
    , isAlignmentId id || isSpecAlignmentId id || isChoiceAlignmentId id
    = intSubstitution core_bind
    | NonRec i _ <- core_bind, isOffsetMethod i
    = offsetSubstitution core_bind
    -- Everything else - nope.
    | otherwise = return $ Left $ CompilationNotSupported core_bind

-- | GHC expects occurrence-analysed unfolding templates. Folding the
-- last lookup can leave a dead offsets let referring to a top-level
-- helper. Drop it before the simplifier removes that helper from scope.
replaceUnfoldingBind :: CoreBind -> CoreBind
replaceUnfoldingBind b
    | NonRec id expr <- b
    , isId id
    , id_info <- idInfo id
    , unfolding@CoreUnfolding{} <- unfoldingInfo id_info
    = let updated = unfolding{uf_tmpl = occurAnalyseExpr expr}
      in NonRec (setIdInfo id (setUnfoldingInfo id_info updated)) expr
    | otherwise = b


-- | Lint a binding
lintBind :: CoreBind -- ^ Core binding to use when returning CompilationError
         -> CoreBind -- ^ Core binding to check
         -> CoreM (Either Error CoreBind) -- ^ Success or failure
lintBind = lintInScope []

lintInScope :: [Var] -> CoreBind -> CoreBind -> CoreM (Either Error CoreBind)
lintInScope scope b_old b@(NonRec id expr) = do
    dyn_flags <- getDynFlags
#if MIN_VERSION_GLASGOW_HASKELL(9,6,0,0)
    let lintConfig = initLintConfig dyn_flags scope
    case lintExpr lintConfig expr of
#else
    case lintExpr dyn_flags scope expr of
#endif
        Just sdoc -> do
#if MIN_VERSION_GLASGOW_HASKELL(9,2,0,0)
            let err = bagToList sdoc
#else
            let err = [sdoc]
#endif
            return $ Left $ CompilationError b_old err
        Nothing ->
            return $ Right b
lintInScope scope b_old b@(Rec bs) = do
    dyn_flags <- getDynFlags
#if MIN_VERSION_GLASGOW_HASKELL(9,6,0,0)
    let lintConfig = initLintConfig dyn_flags scope
    let errs = mapMaybe (\(_,expr) -> lintExpr lintConfig expr) bs
#else
    let errs = mapMaybe (\(_,expr) -> lintExpr dyn_flags scope expr) bs
#endif
#if MIN_VERSION_GLASGOW_HASKELL(9,2,0,0)
    let convert = foldMap bagToList
#else
    let convert = id
#endif
    case errs of
        [] -> return $ Right b
        _  -> return $ Left $ CompilationError b_old (convert errs)

-- | Substitutes the localIds inside the bindings with bodies of provided bindings.
replaceIdsBind :: [CoreBind] -- ^ Replace with - for GStorable bindings
               -> [CoreBind] -- ^ Replace with - for other top-bindings
               -> CoreBind   -- ^ Binding which will have ids replaced.
               -> CoreBind   -- ^ Binding with replaced ids.
replaceIdsBind gstorable_bs other_bs (NonRec id e) = NonRec id (replaceIds gstorable_bs other_bs e)
replaceIdsBind gstorable_bs other_bs (Rec    recs) = Rec $ map (\(id,e) -> (id,replaceIds gstorable_bs other_bs e)) recs

-- | Rebind the entire recursive group locally. Top-level names can be
-- exported or external. Put the original Ids in scope so GHC freshens the
-- binders and consistently rewrites recursive calls and the result.
localRec :: CoreExpr -> [(Id, CoreExpr)] -> CoreExpr
localRec body [] = body
localRec body pairs =
    let local i = setIdNotExported (localiseId i)
        expr = Let (Rec [(local i, rhs) | (i, rhs) <- pairs]) body
        scope = extendVarSetList (exprFreeVars expr) (map fst pairs)
    in substExpr
#if !MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
         (text "localRec")
#endif
         (mkEmptySubst (mkInScopeSet scope)) expr

-- | Substitutes the localIds inside the expressions with bodies of provided bindings.
replaceIds :: [CoreBind] -- ^ Replace with - for GStorable bindins
           -> [CoreBind] -- ^ Replace with - for other top-bindings
           -> CoreExpr   -- ^ Expression which will have ids replaced.
           -> CoreExpr   -- ^ Expression with replaced ids.
replaceIds gstorable_bs other_bs e@(Var id)
    -- For non recs.
    | isLocalId id
    , Just (_,expr) <- find ((id==).fst) $ [(id,expr) | NonRec id expr <- gstorable_bs]
    = replaceIds gstorable_bs other_bs expr
    | isLocalId id
    , Just (_,expr) <- find ((id==).fst) $ [(id,expr) | NonRec id expr <- other_bs]
    = replaceIds gstorable_bs other_bs expr
    -- For recs. The substituted component has to be removed.
    | isLocalId id
    , ([id_here],rest) <- partition (\x -> id `elem` (map fst x)) $ [bs | Rec bs <- gstorable_bs]
    = let gs = [b | b@(NonRec _ _) <- gstorable_bs] ++ map Rec rest
      in localRec (Var id) [(i, replaceIds gs other_bs e') | (i,e') <- id_here]
    | isLocalId id
    , ([id_here],rest) <- partition (\x -> id `elem` (map fst x)) $ [bs | Rec bs <- other_bs]
    = let os = [b | b@(NonRec _ _) <- other_bs] ++ map Rec rest
      in localRec (Var id) [(i, replaceIds gstorable_bs os e') | (i,e') <- id_here]
    -- If is a global id, or id was not found (local inside the expression) - leave it alone.
    | otherwise = e
-- Replace on the left and right side of application.
replaceIds gstorable_bs other_bs (App e1 e2) = App (replaceIds gstorable_bs other_bs e1) (replaceIds gstorable_bs other_bs e2)
-- Replace the body of lambda expressions.
replaceIds gstorable_bs other_bs (Lam id e)  = Lam id (replaceIds gstorable_bs other_bs e)
-- Replace both bindings and the expressions.
replaceIds gstorable_bs other_bs (Let  b e)  = Let (replaceIdsBind gstorable_bs other_bs b) (replaceIds gstorable_bs other_bs e)
-- Replace the case_expression and the altenatives.
replaceIds gstorable_bs other_bs (Case e ev t alts) = do
    let new_e = replaceIds gstorable_bs other_bs e
    let new_alts = map (\(Alt alt ids exprs) -> Alt alt ids (replaceIds gstorable_bs other_bs exprs)) alts
    Case new_e ev t new_alts
-- Replace the expression in Cast
replaceIds gstorable_bs other_bs (Cast e c) = Cast (replaceIds gstorable_bs other_bs e) c
-- Replace the expression in ticks.
replaceIds gstorable_bs other_bs (Tick t e) = Tick t (replaceIds gstorable_bs other_bs e)
-- For anything else - just return it.
replaceIds gstorable_bs other_bs e          = e

-- | Compile ordered binding.
compileGroups :: Flags            -- ^ Error handling.
              -> [[CoreBind]]     -- ^ Ordered gstorable bindings.
              -> [CoreBind]       -- ^ Non-gstorable bindings, used for replacing ids.
              -> CoreM [CoreBind] -- ^ The compiled (or not) bindings.
compileGroups = compileGroupsWithRoots []

-- Recursive methods stay in their original groups. Visit their workers
-- in place even when no enclosing record uses the instance.
compileGroupsWithRoots :: [Id] -> Flags -> [[CoreBind]] -> [CoreBind] -> CoreM [CoreBind]
compileGroupsWithRoots roots flags groups rest = do
    compileGroups_error flags 0 (map CompilationNotSupported recursive)
    edits <- liftIO $ newIORef (emptyVarSet, emptyVarSet, [])
    compiled <- go edits 0 [] recursive prepared
    mapM_ (visit edits (rewriter compiled)) (filter isOffsetMethod roots)
    (_, _, results) <- liftIO $ readIORef edits
    compileGroups_error flags 0 (lefts results)
    return (compiled ++ rights results)
  where
    -- Field types alone miss dependencies through Storable wrappers and
    -- between methods of one instance. Follow references to shared
    -- helpers without substituting their bodies just to find dependencies.
    (methods, recursive) = partition isNonRecBind (concat groups)
    scope = bindersOfBinds (rest ++ methods ++ recursive)
    helperBinds = flattenBinds rest
    helpers = mkVarEnv helperBinds
    -- Only follow helpers reachable from peek and poke. Unrelated
    -- callers can share a layout constant without making it an index.
    accessors = [(i, rhs) | NonRec i rhs <- methods, isOffsetMethod i]
    withHelpers = transCloVarSet (dependencies helpers (const True))
    reachable = withHelpers $
        unionVarSets (mkVarSet (filter isOffsetMethod roots) : map (exprFreeVars . snd) accessors)
    called = [(i, rhs) | (i, rhs) <- helperBinds, i `elemVarSet` reachable]
    raw = [(i, stripTicksE (const True) rhs) | (i, rhs) <- accessors ++ called]
    -- An index can travel through several helpers before reaching (!!).
    -- Classify their callers too, without expanding the shared bodies.
    selectors = findSelectors [] raw
    -- A top-level indexing loop only calls itself. Recognise its shape
    -- directly so calls to it keep their index lazy, just like local loops.
    selects known (i, rhs) = indexLoop (\_ _ -> True) i rhs || selector known rhs
    findSelectors known pending = case partition (selects known) pending of
        ([], _) -> known
        (more, others) -> findSelectors (map (uncurry IndexSelector) more ++ known) others
    -- An inlined lookup can use a floated index again in its negative
    -- guard. Follow integer and Boolean aliases to keep the guard lazy.
    floatedIndices = transCloVarSet (dependencies helpers indexDependency) $
        unionVarSets [indexInputs selectors rhs | (_, rhs) <- raw]
    -- Only membership matters for this union.
    dependencies env keep ids = unionVarSets
        [exprFreeVars rhs | i <- nonDetEltsUniqSet ids, isId i
                          , Just rhs <- [lookupVarEnv env i], keep rhs]
    prepared = [(b, replaceIdsBind shared [] b, withHelpers (exprFreeVars rhs))
               | b@(NonRec _ rhs) <- methods]

    -- The interpreter may need a whole chain of helper functions to
    -- evaluate a field size. Keep each reachable function once in its
    -- local binding group instead of copying it at every call site.
    -- Follow only the bindings that we put in the group. Crossing an
    -- intervening value would copy its dependencies again on substitution.
    functions = [(i, e) | NonRec i e@(Lam x _) <- rest, isId x]
    withFunctions = transCloVarSet (dependencies (mkVarEnv functions) (const True))
    shared = map share rest
    share (NonRec i (Lam x body)) | isId x =
        let deps = withFunctions (exprFreeVars body)
            -- The interpreter needs only the new local definitions.
            -- Stable unfoldings can still refer to the original helpers.
            needed = [(setIdInfo f vanillaIdInfo, rhs)
                     | (f, rhs) <- functions, f `elemVarSet` deps]
        in NonRec i (Lam x (localRec body needed))
    share b = b

    -- Each dependency layer shares its set of static alignments.
    rewriter done = rewriteOffsets known (replaceIds done shared)
      where
        known = knownAlignments
            [replaceIds done [] rhs | (NonRec i _, NonRec _ rhs, _) <- prepared
                                    , not (isOffsetMethod i)]

    go _ _ done failed [] = return (done ++ failed)
    go edits depth done failed pending = do
        let remaining = mkVarSet [i | (NonRec i _, _, _) <- pending]
            (blocked, ready) = partition (\(_, _, deps) -> deps `intersectsVarSet` remaining) pending
        if null ready
            then do
                let originals = [b | (b, _, _) <- blocked]
                compileGroups_error flags depth [OrderingFailedBinds depth originals]
                return (done ++ failed ++ originals)
            else do
                results <- mapM (compile edits done (rewriter done)) ready
                compileGroups_error flags depth (lefts results)
                let skipped = [b | ((b, _, _), Left _) <- zip ready results]
                go edits (depth+1) (rights results ++ done) (skipped ++ failed) blocked

    -- A helper may be used by several methods and by ordinary code.
    -- Mark it before descending so recursive calls keep their binders.
    -- Only refresh unfoldings for methods and helpers with edits.
    visit edits rewrite i
        | indexDependency (Var i), i `elemVarSet` floatedIndices = return ()
        | Just rhs <- lookupVarEnv helpers i = do
            (seen, _, _) <- liftIO $ readIORef edits
            unless (i `elemVarSet` seen) $ do
                liftIO $ modifyIORef' edits (\(s, ids, bs) -> (extendVarSet s i, ids, bs))
                changed <- liftIO $ newIORef False
                rhs' <- rewrite (visit edits rewrite)
                           (liftIO $ writeIORef changed True) selectors rhs
                update <- liftIO $ readIORef changed
                -- A stable unfolding can still contain the original lookups
                -- after they float into separate bindings. Refresh callers
                -- of edited helpers as well as the method workers themselves.
                (_, updated, _) <- liftIO $ readIORef edits
                when (update || isOffsetMethod i || exprFreeVars rhs `intersectsVarSet` updated) $ do
                    result <- lintInScope scope (NonRec i rhs) (replaceUnfoldingBind (NonRec i rhs'))
                    let record (s, ids, bs) =
                            (s, if isRight result then extendVarSet ids i else ids, result : bs)
                    liftIO $ modifyIORef' edits record
        | otherwise = return ()

    -- Diagnostics may refer to a subexpression. Always retain the entire
    -- original binding as the fallback, including its unfolding.
    compile edits _ rewrite (original@(NonRec i rhs), _, _)
        | isOffsetMethod i = do
            rhs' <- rewrite (visit edits rewrite) (return ()) selectors rhs
            lintInScope scope original (replaceUnfoldingBind (NonRec i rhs'))
    compile _ done _ (original, expanded, deps) = do
        let b | isEmptyVarSet deps = expanded
              | otherwise = replaceIdsBind done [] expanded
        case b of
            NonRec _ e | not (closed e) ->
                return $ Left $ CompilationError original [text "A local dependency could not be resolved"]
            _ -> do
                result <- compileGStorableBind b
                case result of
                    Right bind -> lintBind original (replaceUnfoldingBind bind)
                    Left err -> return (Left err)

-- | Report errors during the compileGroups stage.
compileGroups_error :: Flags -> Int -> [Error] -> CoreM ()
compileGroups_error flags d errors = do
   let (Flags verb to_crash) = flags
       -- To crash handler
       crasher errs = case errs of
           []   -> return ()
           _    -> error "Crashing..."
       -- Print header for this type of errors
       print_header txt = case verb of
           None  -> empty
           other ->    text "Errors while compiling and substituting bindings at depth " <+> int d <> text ":"
                    $$ nest 4 txt
       -- Print errors themselves
       printer errs = case errs of
           [] -> return ()
           -- Print with header
           ls ->  putMsg $ print_header (vcat (map (pprError verb) errs))
   printer errors
   when to_crash $ crasher errors
