{-# LANGUAGE CPP #-}
module Main where

import Control.Exception (evaluate)
import Control.Monad (forM_, unless)
import System.Timeout (timeout)
import Foreign.Storable.Generic.Plugin.Internal.Compile (indexInputs, replaceIdsBind)
#if MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
import GHC.Plugins
import GHC.Types.Unique (mkUnique)
#else
import GhcPlugins
import Unique (mkUnique)
#endif

-- Build the same Core on every supported GHC, regardless of which helpers
-- the simplifier happens to keep in a particular client.
boolId :: Int -> Id
boolId n = mkSysLocal (fsLit ("x" ++ show n)) (mkUnique 'z' (fromIntegral n))
#if MIN_VERSION_GLASGOW_HASKELL(9,0,1,0)
  manyDataConTy
#endif
  boolTy

-- A module can contain deeply nested local functions unrelated to the
-- instance. Rescanning each lambda to classify it as a selector used to
-- double the work at every level. This tree has no list lookups.
checkIndexScan :: IO ()
checkIndexScan = do
  let intId n = setIdType (boolId n) intTy
      nested 0 v = Var v
      nested n v =
        let x = intId (2*n)
            rhs = Lam x (nested (n-1) x)
            f = setIdType (boolId (2*n + 1)) (exprType rhs)
        in Let (NonRec f rhs) (App (Var f) (Var v))
      uses = indexInputs [] (nested 28 (intId 1))
  result <- timeout 5000000 (evaluate (isEmptyVarSet uses))
  case result of
    Nothing -> fail "Index scan timed out on nested functions"
    Just False -> fail "Index scan found a spurious index"
    Just True -> return ()

main :: IO ()
main = do
  checkIndexScan
  let entry = boolId 1
      k = boolId 2
      unused = boolId 3
      f = setIdExported (boolId 4)
      g = setIdExported (boolId 5)
      trueId = dataConWorkId trueDataCon
      defs = [ NonRec k (Var trueId)
             , Rec [(f, Var g), (g, Let (NonRec unused (Var f)) (Var k))]
             ]
      fresh i = isLocalId i && not (isExportedId i || isExternalName (varName i))
                && i /= f && i /= g
      -- Both recursive calls and the result must refer to the new binders.
      valid x (Let (Rec [(f', Var toG), (g', Let (NonRec _ (Var toF)) (Var dep))]) (Var result)) =
        all fresh [f', g', toG, toF, result] && f' /= g'
        && f' == toF && g' == toG && dep == trueId
        && result == (if x == f then f' else g')
      valid _ _ = False

  forM_ [("GStorable", defs, []), ("other", [], defs)] $ \(side, left, right) ->
    forM_ [("f", f), ("g", g)] $ \(name, x) ->
      case replaceIdsBind left right (NonRec entry (Var x)) of
        NonRec _ rhs -> do
          let label = side ++ " group, entry " ++ name
          unless (isEmptyVarSet (exprFreeVars rhs)) (fail (label ++ " has free local variables"))
          unless (valid x rhs) (fail (label ++ " has incorrect local bindings"))
        Rec _ -> fail "Substitution changed the outer binding to Rec"
