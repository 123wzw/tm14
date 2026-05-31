{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ExistentialQuantification #-}

module DSP.Optimizer.DCE where

import DSP.Types
import DSP.EDSL
import Data.Text (Text)
import qualified Data.Text as T
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map (Map)
import qualified Data.Map as Map

data SomeNode = forall a. NumType a => SomeNode (DSP a)

collectUsedVars :: NumType a => DSP a -> Set Text
collectUsedVars = go Set.empty
  where
    go :: NumType a => Set Text -> DSP a -> Set Text
    go used dsp = case dsp of
      Var name -> Set.insert name used
      Add l r -> go (go used l) r
      Sub l r -> go (go used l) r
      Mul l r -> go (go used l) r
      Div l r -> go (go used l) r
      Neg v -> go used v
      Abs v -> go used v
      Sin v -> go used v
      Cos v -> go used v
      Exp v -> go used v
      Log v -> go used v
      Sqrt v -> go used v
      Delay _ v -> go used v
      Let name val body ->
        let usedInBody = go used (body (Var name))
        in if Set.member name usedInBody
             then go usedInBody val
             else usedInBody
      FIR _ v -> go used v
      Output _ v -> go used v
      Complex r i -> go (go used r) i
      RealPart v -> go used v
      ImagPart v -> go used v
      Conj v -> go used v
      _ -> used

removeDeadCode :: NumType a => DSP a -> DSP a
removeDeadCode dsp =
  let usedVars = collectUsedVars dsp
  in eliminateDead usedVars dsp
  where
    eliminateDead :: NumType a => Set Text -> DSP a -> DSP a
    eliminateDead used dsp' = case dsp' of
      Let name val body ->
        if Set.member name used
          then Let name (eliminateDead used val) (\v -> eliminateDead used (body v))
          else eliminateDead (Set.delete name used) (body (Var name))
      Add l r -> Add (eliminateDead used l) (eliminateDead used r)
      Sub l r -> Sub (eliminateDead used l) (eliminateDead used r)
      Mul l r -> Mul (eliminateDead used l) (eliminateDead used r)
      Div l r -> Div (eliminateDead used l) (eliminateDead used r)
      Neg v -> Neg (eliminateDead used v)
      Abs v -> Abs (eliminateDead used v)
      Sin v -> Sin (eliminateDead used v)
      Cos v -> Cos (eliminateDead used v)
      Exp v -> Exp (eliminateDead used v)
      Log v -> Log (eliminateDead used v)
      Sqrt v -> Sqrt (eliminateDead used v)
      Delay n v -> Delay n (eliminateDead used v)
      FIR taps v -> FIR taps (eliminateDead used v)
      Output name v -> Output name (eliminateDead used v)
      Complex r i -> Complex (eliminateDead used r) (eliminateDead used i)
      RealPart v -> RealPart (eliminateDead used v)
      ImagPart v -> ImagPart (eliminateDead used v)
      Conj v -> Conj (eliminateDead used v)
      other -> other

eliminateUnusedLets :: NumType a => DSP a -> DSP a
eliminateUnusedLets dsp = case dsp of
  Let name val body ->
    let body' = eliminateUnusedLets (body (Var name))
        used = collectUsedVars body'
    in if Set.member name used
         then Let name (eliminateUnusedLets val) (\v -> eliminateUnusedLets (body v))
         else body'
  Add l r -> Add (eliminateUnusedLets l) (eliminateUnusedLets r)
  Sub l r -> Sub (eliminateUnusedLets l) (eliminateUnusedLets r)
  Mul l r -> Mul (eliminateUnusedLets l) (eliminateUnusedLets r)
  Div l r -> Div (eliminateUnusedLets l) (eliminateUnusedLets r)
  Neg v -> Neg (eliminateUnusedLets v)
  Abs v -> Abs (eliminateUnusedLets v)
  Sin v -> Sin (eliminateUnusedLets v)
  Cos v -> Cos (eliminateUnusedLets v)
  Exp v -> Exp (eliminateUnusedLets v)
  Log v -> Log (eliminateUnusedLets v)
  Sqrt v -> Sqrt (eliminateUnusedLets v)
  Delay n v -> Delay n (eliminateUnusedLets v)
  FIR taps v -> FIR taps (eliminateUnusedLets v)
  Output name v -> Output name (eliminateUnusedLets v)
  other -> other

countNodes :: DSP a -> Int
countNodes dsp = case dsp of
  Const _ -> 1
  Var _ -> 1
  Input _ -> 1
  Output _ v -> 1 + countNodes v
  Add l r -> 1 + countNodes l + countNodes r
  Sub l r -> 1 + countNodes l + countNodes r
  Mul l r -> 1 + countNodes l + countNodes r
  Div l r -> 1 + countNodes l + countNodes r
  Neg v -> 1 + countNodes v
  Abs v -> 1 + countNodes v
  Sin v -> 1 + countNodes v
  Cos v -> 1 + countNodes v
  Exp v -> 1 + countNodes v
  Log v -> 1 + countNodes v
  Sqrt v -> 1 + countNodes v
  Delay _ v -> 1 + countNodes v
  Let _ v body -> 1 + countNodes v + countNodes (body (Var ""))
  FIR _ v -> 1 + countNodes v
  Complex r i -> 1 + countNodes r + countNodes i
  RealPart v -> 1 + countNodes v
  ImagPart v -> 1 + countNodes v
  Conj v -> 1 + countNodes v
  _ -> 1

countLets :: DSP a -> Int
countLets dsp = case dsp of
  Let _ v body -> 1 + countLets v + countLets (body (Var ""))
  Add l r -> countLets l + countLets r
  Sub l r -> countLets l + countLets r
  Mul l r -> countLets l + countLets r
  Div l r -> countLets l + countLets r
  Neg v -> countLets v
  Abs v -> countLets v
  Sin v -> countLets v
  Cos v -> countLets v
  Exp v -> countLets v
  Log v -> countLets v
  Sqrt v -> countLets v
  Delay _ v -> countLets v
  FIR _ v -> countLets v
  Output _ v -> countLets v
  _ -> 0

eliminateDeadCode :: NumType a => DSP a -> DSP a
eliminateDeadCode = removeDeadCode

dceStats :: NumType a => DSP a -> (Int, Int, Int, Int)
dceStats dsp =
  let beforeNodes = countNodes dsp
      beforeLets = countLets dsp
      optimized = eliminateDeadCode dsp
      afterNodes = countNodes optimized
      afterLets = countLets optimized
  in (beforeNodes, afterNodes, beforeLets, afterLets)

commonSubexpressionElimination :: NumType a => DSP a -> DSP a
commonSubexpressionElimination dsp =
  fst $ runCSE dsp Map.empty 0
  where
    runCSE :: NumType a => DSP a -> Map Text (Text, DSP a) -> Int -> (DSP a, Int)
    runCSE expr env counter = case expr of
      Add l r ->
        let (l', c1) = runCSE l env counter
            (r', c2) = runCSE r' env c1
            key = T.pack $ "add_" ++ show l' ++ "_" ++ show r'
        in case Map.lookup key env of
             Just (name, _) -> (Var name, c2)
             Nothing ->
               let newName = T.pack $ "cse_" ++ show c2
                   newEnv = Map.insert key (newName, Add l' r') env
               in (Let newName (Add l' r') Var, c2 + 1)
      Mul l r ->
        let (l', c1) = runCSE l env counter
            (r', c2) = runCSE r' env c1
            key = T.pack $ "mul_" ++ show l' ++ "_" ++ show r'
        in case Map.lookup key env of
             Just (name, _) -> (Var name, c2)
             Nothing ->
               let newName = T.pack $ "cse_" ++ show c2
                   newEnv = Map.insert key (newName, Mul l' r') env
               in (Let newName (Mul l' r') Var, c2 + 1)
      other -> (other, counter)

optimizeDCE :: NumType a => DSP a -> DSP a
optimizeDCE = commonSubexpressionElimination . eliminateDeadCode . eliminateUnusedLets
