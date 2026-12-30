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
    , caseExprIndex
    -- GStorable compilation-substitution
    , compileGStorableBind
    , lintBind
    , replaceIdsBind
    , compileGroups
    )

where

import Prelude hiding ((<>))

#if MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
import GHC.Plugins (collectArgs, exprType, nameModule_maybe, moduleName, moduleNameString,
                     VarSet, isEmptyVarSet, emptyVarSet, unionVarSet, unionVarSets, elemVarSet)
import GHC.Plugins (localiseId, setIdNotExported, mkEmptySubst, mkInScopeSet, exprFreeVars, extendVarSetList, substExpr)
import GHC.Core (Bind(..),Expr(..), CoreExpr, CoreBind, CoreProgram, Alt(..), AltCon(..), isId, Unfolding(..))
import GHC.Types.Literal (Literal(..))
import GHC.Types.Id      (isLocalId, isGlobalId,setIdInfo, Id)
import GHC.Types.Id.Info (IdInfo(..), setUnfoldingInfo, unfoldingInfo)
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
import GHC.Builtin.Types.Prim (intPrimTy, intPrimTyCon)
#elif MIN_VERSION_GLASGOW_HASKELL(8,2,1,0)
import GhcPlugins (collectArgs, exprType, nameModule_maybe, moduleName, moduleNameString,
                     VarSet, isEmptyVarSet, emptyVarSet, unionVarSet, unionVarSets, elemVarSet)
import GhcPlugins (localiseId, setIdNotExported, mkEmptySubst, mkInScopeSet, exprFreeVars, extendVarSetList, substExpr)
import CoreSyn (Bind(..),Expr(..), CoreExpr, CoreBind, CoreProgram, Alt, AltCon(..), isId, Unfolding(..))
import Literal (Literal(..))
import Id  (isLocalId, isGlobalId,setIdInfo, Id)
import IdInfo (IdInfo(..), setUnfoldingInfo)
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
import TysPrim (intPrimTy, intPrimTyCon)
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

import Data.Functor.Compose (Compose(..))
import Data.List
import Data.Maybe
import Data.Either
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
tryCompileExpr id core_expr  = do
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
#if   MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
intLiteral i =  Lit $ LitNumber LitNumInt (fromIntegral i)
#elif MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
intLiteral i =  Lit $ LitNumber LitNumInt (fromIntegral i) intPrimTy
#else
intLiteral i = Lit $ MachInt $ fromIntegral i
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

-- | For gsizeOf and galignment - calculate the variables.
intSubstitution :: CoreBind -> CoreM (Either Error CoreBind)
intSubstitution b@(Rec    _) = return $ Left $ CompilationNotSupported b
#if MIN_VERSION_GLASGOW_HASKELL(8,8,1,0)
#endif
-- For GSTORABLE_SUMTYPES
intSubstitution b@(NonRec id (Lam l1 l@(Lam l2 e@(Lam l3 expr)))) = do
    -- Get HscEnv
    hsc_env     <- getHscEnv
    -- Try the subtitution.
    the_integer <- tryCompileExpr id expr :: CoreM (Either Error Int)
    let m_t      = getGStorableType (varType id)
    case m_t of
        Just t ->  return $ NonRec id <$> (Lam l1 <$> (Lam l2 <$> (intToExpr t <$> the_integer)))
        Nothing ->
            return the_integer >> return $ Left $ CompilationError b [text "Type not found"]
-- Without GSTORABLE_SUMPTYPES
intSubstitution b@(NonRec id (Lam l1 expr)) = do
    -- Get HscEnv
    hsc_env     <- getHscEnv
    -- Try the subtitution.
    the_integer <- tryCompileExpr id expr :: CoreM (Either Error Int)
    let m_t      = getGStorableType (varType id)
    case m_t of
        Just t ->  return $ NonRec id <$> (intToExpr t <$> the_integer)
        Nothing ->
            return the_integer >> return $ Left $ CompilationError b [text "Type not found"]
-- For GHC <= 8.6.5
intSubstitution b@(NonRec id e@(App expr g)) = case expr of
     Lam _ (Lam _ (Lam _ e)) -> intSubstitution $ NonRec id expr
     App e t                 -> do
        subs <- intSubstitution $ NonRec id e
        case subs of
            Right (NonRec i (Lam l1 (Lam l2 e)) ) -> return (Right $ NonRec i e)
            err                                   -> return err
     _                       -> intSubstitutionWorker id expr
intSubstitution b@(NonRec id (Case _ _ _ _)) = error $ "am case"
intSubstitution b@(NonRec id (Let _ _)) = error $ "am let"
intSubstitution b@(NonRec id e) = error $ showSDocUnsafe $ ppr e

intSubstitutionWorker id expr = do
    -- Get HscEnv
    hsc_env     <- getHscEnv
    -- Try the subtitution.
    the_integer <- tryCompileExpr id expr :: CoreM (Either Error Int)
    -- Get the type.
    let m_t      = getGStorableType (varType id)
    case m_t of
        Just t ->  return $ NonRec id <$> (intToExpr t <$> the_integer)
        -- If the compilation error occured, first return it.
        Nothing ->
            return the_integer >> return $ Left $ CompilationError (NonRec id expr) [text "Type not found"]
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
                 | IntPrimVal  Id CoreExpr

-- | Get 'Id' from 'OffsetScope'
getScopeId   :: OffsetScope -> Id
getScopeId (IntList      id _) = id
getScopeId (IntPrimVal   id _) = id

-- | Get 'CoreExpr' from 'OffsetScope'
getScopeExpr :: OffsetScope -> CoreExpr
getScopeExpr (IntList      _ expr) = expr
getScopeExpr (IntPrimVal   _ expr) = expr

instance Outputable OffsetScope where
    ppr (IntList    id expr) = ppr id <+> ppr (getUnique id) <+> comma <+> ppr expr
    ppr (IntPrimVal id expr) = ppr id <+> ppr (getUnique id) <+> comma <+> ppr expr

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
inScopeAll scope e = getScopeExpr <$> lookupScope scope e

lookupScope :: [OffsetScope] -> CoreExpr -> Maybe OffsetScope
lookupScope scope (Var i) = find (matches . getScopeId) scope
  where
    matches v = v == i && getOccName (varName v) == getOccName (varName i)
lookupScope _ _ = Nothing


-- | Both the boxed (!!) and its worker occur in optimised Core.
-- Newer versions of base pass a call stack too.
isIndexer :: Id -> Bool
isIndexer i = any (\m -> fromModule m ["!!", "$w!!"] i)
                 ["GHC.List", "GHC.Internal.List"]

-- Only recognise the layout helpers from derive-storable. In particular,
-- an ordinary list called "offsets" need not even contain Ints.
fromModule :: String -> [String] -> Id -> Bool
fromModule modName names i =
    occNameString (getOccName (varName i)) `elem` names &&
    fmap (moduleNameString . moduleName) (nameModule_maybe (varName i))
        == Just modName

isLayoutHelper :: [String] -> Id -> Bool
isLayoutHelper = fromModule "Foreign.Storable.Generic.Tools"

isOffsets :: CoreExpr -> Bool
isOffsets (App (Var f) _) = isLayoutHelper ["calcOffsets"] f
isOffsets _ = False

offsetList :: [OffsetScope] -> CoreExpr -> Maybe CoreExpr
offsetList scope e
    | isOffsets e = Just e
    | Just (IntList _ list) <- lookupScope scope e = Just list
    | otherwise = Nothing

-- See Note [Offset substitution]. replaceIds brings a floated loop back
-- into the expression as a local recursive binding.
indexer :: CoreExpr -> Maybe Id
indexer f = case collectArgs f of
    (Var i, _) | isIndexer i -> Just i
    (Let (Rec [(loop, body)]) (Var result), [])
        | loop == result
        , Lam xs (Lam ix (Case (Var arg) _ _ alts)) <- body
        , xs == arg
        , [Alt (DataAlt nil) [] _, Alt (DataAlt cons) [y, ys] step] <- alts
        , nil == nilDataCon, cons == consDataCon
        , let used = exprFreeVars step
        , all (`elemVarSet` used) [loop, ix, y, ys]
        -> Just loop
    _ -> Nothing

closed :: CoreExpr -> Bool
closed = isEmptyVarSet . exprFreeVars

-- Expand type synonyms such as Alignment before checking the result.
returns :: TyCon -> CoreExpr -> Bool
returns tc e = case splitTyConApp_maybe (exprType e) of
    Just (t, []) -> tc == t
    _ -> False

-- | Rebuild a closed, boxed Int lookup. Keep all original arguments,
-- including the call stack if present. Substitute known index operands.
caseExprIndex :: [OffsetScope] -> CoreExpr -> Maybe CoreExpr
caseExprIndex scope = fmap snd . offsetLookup scope

offsetLookup :: [OffsetScope] -> CoreExpr -> Maybe (Id, CoreExpr)
offsetLookup scope (App (App f offsets) ix)
    | Just list <- offsetList scope offsets
    , Just i <- indexer f
    , let call = App (App f list) (operand ix)
    , closed call, returns intTyCon call
    = Just (i, call)
  where
    operand (App a b) = App (operand a) (operand b)
    operand e = fromMaybe e (inScopeAll scope e)
offsetLookup _ _ = Nothing

-- GHC 8.2 and 8.4 leave some field counts as boxed Ints. Only consider
-- unboxings whose results are actually used as indices in offset lookups.
indexInputs :: [OffsetScope] -> CoreExpr -> VarSet
indexInputs scope = collect
  where
    collect (App (App f offsets) ix)
        | Just list <- offsetList scope offsets, closed list
        , Just _ <- indexer f = exprFreeVars ix
    collect (App a b) = collect a `unionVarSet` collect b
    collect (Cast e _) = collect e
    collect (Tick _ e) = collect e
    collect (Lam _ e) = collect e
    collect (Let (NonRec i rhs) e)
        | isOffsets rhs = indexInputs (IntList i rhs : scope) e
    collect (Let b e) = unionVarSets (map collect (e : getExprsBind b))
    collect (Case e _ _ alts) =
        unionVarSets (map collect (e : [rhs | Alt _ _ rhs <- alts]))
    collect _ = emptyVarSet

-- Sums need the payload alignment and the number of tags in each
-- subtree. Some compilers expose the Int# workers. Box their results
-- before passing them to the interpreter and put an Int# back in Core.
payloadLayout :: CoreExpr -> Maybe (Id, CoreExpr, Int -> CoreExpr)
payloadLayout e
    | (Var f, _) <- collectArgs e
    , isLayoutHelper ["calcAlignment", "$wcalcAlignment"] f ||
        fromModule "Foreign.Storable.Generic.Tools.TypeFuns" ["sumArity", "$wsumArity"] f
    , closed e
    = case splitTyConApp_maybe (exprType e) of
        Just (tc, [])
            | tc == intTyCon -> Just (f, e, boxedInt)
            | tc == intPrimTyCon ->
                Just (f, App (Var (dataConWorkId intDataCon)) e, intLiteral)
        _ -> Nothing
    | otherwise = Nothing

-- GHC 8.2 and 8.4 may inline a sum subtree's KnownNat conversion.
-- Look for the Integer -> Natural -> Int conversion of a literal.
-- It can also occur under a subtraction of two constructor counts.
inlinedArity :: CoreExpr -> Bool
#if !MIN_VERSION_GLASGOW_HASKELL(8,6,0,0)
inlinedArity e@(Case (Lit (LitInteger n _)) _ _ _) =
    let uses name = any (fromModule "GHC.Integer.Type" [name]) (getIdsExpr e)
    in n >= 0 && uses "wordToInteger" && uses "integerToInt"
inlinedArity (Case arg _ _ [Alt DEFAULT [] e])
    | (Var f, _) <- collectArgs arg
    , fromModule "Foreign.Storable.Generic.Tools.TypeFuns" ["$wsumArity"] f
    = inlinedArity e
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
offsetSubstitutionTree initial root = getCompose (go initial root)
  where
    inputs = indexInputs initial root

    go :: [OffsetScope] -> CoreExpr -> Compose CoreM (Either Error) CoreExpr
    go _ e@(Var _) = pure (fromMaybe e (inScopeAll initial e))
    go scope e@(App a b)
        | Just (i, call) <- offsetLookup scope e = compile i call boxedInt
        | Just (i, call, result) <- payloadLayout e = compile i call result
        | otherwise = App <$> go scope a <*> go scope b
    go scope (Cast e c) = (\x -> Cast x c) <$> go scope e
    go scope (Tick t e) = Tick t <$> go scope e
    go scope (Lam b e) = Lam b <$> go scope e
    -- Preserve sharing if a dynamic index still refers to this list.
    go scope (Let b@(NonRec i rhs) e)
        | isOffsets rhs, closed rhs = Let b <$> go (IntList i rhs : scope) e
    go scope (Let b e) = Let <$> binding b <*> go scope e
      where
        binding (NonRec i rhs) = NonRec i <$> go scope rhs
        binding (Rec pairs) = Rec <$> traverse (\(i, rhs) -> (,) i <$> go scope rhs) pairs
    go scope (Case scrut b t [Alt (DataAlt con) [x] rhs])
        | con == intDataCon
        , x `elemVarSet` inputs || inlinedArity scrut
        , closed scrut
        = Compose $ do
            value <- exprToIntVal x scrut
            case value of
                Left err -> return (Left err)
                Right val -> do
                    let boxed = App (Var (dataConWorkId intDataCon)) (getScopeExpr val)
                        rebuild body = Case boxed b t [Alt (DataAlt con) [x] body]
                    getCompose (rebuild <$> go (val : scope) rhs)
    go scope (Case scrut b t alts) =
        (\s -> Case s b t) <$> go scope scrut <*> traverse visit alts
      where
        visit (Alt a xs rhs) = Alt a xs <$> go scope rhs
    go _ e = pure e

    compile :: Id -> CoreExpr -> (Int -> CoreExpr) -> Compose CoreM (Either Error) CoreExpr
    compile i call result = Compose $ fmap (fmap result) (tryCompileExpr i call)

-----------------
-- compilation --
-----------------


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
    -- Substitute offsets in peeks.
    | (NonRec id expr) <- core_bind
    , isPeekId id      || isSpecPeekId id || isChoicePeekId id
    = offsetSubstitution core_bind
    -- Substitute offsets in pokes.
    | (NonRec id expr) <- core_bind
    , isPokeId id      || isSpecPokeId id || isChoicePokeId id
    = offsetSubstitution core_bind
    -- Everything else - nope.
    | otherwise = return $ Left $ CompilationNotSupported core_bind

-- | Put the expression back into the unfolding core expr.
replaceUnfoldingBind :: CoreBind -> CoreBind
replaceUnfoldingBind b
    | NonRec id expr <- b
    , isId id
    , id_info <- idInfo id
    , unfolding@CoreUnfolding{} <- unfoldingInfo id_info
    = NonRec (setIdInfo id $ setUnfoldingInfo id_info unfolding{uf_tmpl = expr} ) expr
    | otherwise = b


-- | Lint a binding
lintBind :: CoreBind -- ^ Core binding to use when returning CompilationError
         -> CoreBind -- ^ Core binding to check
         -> CoreM (Either Error CoreBind) -- ^ Success or failure
lintBind b_old b@(NonRec id expr) = do
    dyn_flags <- getDynFlags
#if MIN_VERSION_GLASGOW_HASKELL(9,6,0,0)
    let lintConfig = initLintConfig dyn_flags []
    case lintExpr lintConfig expr of
#else
    case lintExpr dyn_flags [] expr of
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
lintBind b_old b@(Rec bs) = do
    dyn_flags <- getDynFlags
#if MIN_VERSION_GLASGOW_HASKELL(9,6,0,0)
    let lintConfig = initLintConfig dyn_flags []
    let errs = mapMaybe (\(_,expr) -> lintExpr lintConfig expr) bs
#else
    let errs = mapMaybe (\(_,expr) -> lintExpr dyn_flags [] expr) bs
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
localRec :: Id -> [(Id, CoreExpr)] -> CoreExpr
localRec target pairs =
    let local i = setIdNotExported (localiseId i)
        expr = Let (Rec [(local i, rhs) | (i, rhs) <- pairs]) (Var target)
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
      in localRec id [(i, replaceIds gs other_bs e') | (i,e') <- id_here]
    | isLocalId id
    , ([id_here],rest) <- partition (\x -> id `elem` (map fst x)) $ [bs | Rec bs <- other_bs]
    = let os = [b | b@(NonRec _ _) <- other_bs] ++ map Rec rest
      in localRec id [(i, replaceIds gstorable_bs os e') | (i,e') <- id_here]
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
compileGroups flags bind_groups bind_rest = compileGroups_rec flags 0 bind_groups bind_rest [] []


-- | The insides of compileGroups method.
compileGroups_rec :: Flags         -- ^ For error handling.
                  -> Int           -- ^ Depth, useful for debugging.
                  -> [[CoreBind]]  -- ^ Ordered GStorable bindings.
                  -> [CoreBind]    -- ^ Other top-level bindings
                  -> [CoreBind]    -- ^ Succesfull substitutions.
                  -> [CoreBind]    -- ^ Unsuccesfull substitutions.
                  -> CoreM [CoreBind] -- ^ Both successfull and unsuccesfull subtitutions.
compileGroups_rec flags _ []       bind_rest subs not_subs = return $ concat [subs,not_subs]
compileGroups_rec flags d (bg:bgs) bind_rest subs not_subs = do
    let layer_replaced = map (replaceIdsBind bind_rest subs) bg
    -- Compile and then lint.
        compile_and_lint bind = do
            e_compiled <- compileGStorableBind bind
            -- Monad transformers would be nice here.
            case e_compiled of
                Right bind' -> lintBind bind (replaceUnfoldingBind bind')
                _           -> return e_compiled
    -- Compiled (or not) expressions
    e_compiled <- mapM compile_and_lint layer_replaced
    let errors = lefts e_compiled
        compiled  = rights e_compiled

    -- Handle errors
    not_compiled <- compileGroups_error flags d errors
    -- Next iteration.
    compileGroups_rec flags (d+1) bgs bind_rest (concat [compiled,subs]) (concat [not_compiled, not_subs])

-- | Handle errors during the compileGroups stage.
compileGroups_error :: Flags            -- ^ Error handling
                    -> Int              -- ^ Current iteration
                    -> [Error]          -- ^ List of errors
                    -> CoreM [CoreBind] -- ^ Bindings from errors.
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
       -- Get the bindings from errors.
       ungroup err = case err of
           (CompilationNotSupported bind)   -> Just bind
           (CompilationError        bind _) -> Just bind
           -- If we get Nothing, we will probably get missing symbols.
           -- TODO: Handle such situations.
           _                               -> Nothing

   -- Print errors
   printer errors
   -- Crash if conditions are met
   when to_crash $ crasher errors
   -- Return bindings
   return $ mapMaybe ungroup errors
