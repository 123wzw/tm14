{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module DSP.Optimizer.ConstProp where

import DSP.Types
import DSP.EDSL
import Data.Text (Text)
import qualified Data.Text as T
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (isJust, fromJust)

data ConstValue
  = ConstDouble Double
  | ConstFloat Float
  | ConstInt Integer
  | ConstComplex (Complex Double)
  | Unknown
  deriving (Eq, Show)

type ConstEnv = Map Text ConstValue

constFold :: NumType a => DSP a -> DSP a
constFold dsp =
  let (result, _) = runConstProp (constProp dsp) Map.empty
  in result

runConstProp :: ConstPropM a -> ConstEnv -> (a, ConstEnv)
runConstProp m env = m env

type ConstPropM a = ConstEnv -> (a, ConstEnv)

constProp :: NumType a => DSP a -> ConstPropM (DSP a)
constProp dsp env = case dsp of
  Const val -> (Const val, Map.insert (showVal val) (toConstValue val) env)
    where
      showVal :: NumType a => a -> Text
      showVal v = T.pack $ show v
      
      toConstValue :: NumType a => a -> ConstValue
      toConstValue v = case typeTag (Proxy :: Proxy a) of
        DoubleT -> ConstDouble (realToFrac v)
        FloatT -> ConstFloat (realToFrac v)
        Int32T -> ConstInt (fromIntegral v)
        ComplexT -> case v of
          Complex r i -> ConstComplex (Complex (realToFrac r) (realToFrac i))

  Var name -> case Map.lookup name env of
    Just (ConstDouble d) -> (Const (realToFrac d), env)
    Just (ConstFloat f) -> (Const (realToFrac f), env)
    Just (ConstInt i) -> (Const (fromIntegral i), env)
    _ -> (Var name, env)

  Add l r ->
    let (l', env1) = constProp l env
        (r', env2) = constProp r env1
    in case (l', r') of
         (Const lv, Const rv) -> (Const (lv + rv), env2)
         _ -> (Add l' r', env2)

  Sub l r ->
    let (l', env1) = constProp l env
        (r', env2) = constProp r env1
    in case (l', r') of
         (Const lv, Const rv) -> (Const (lv - rv), env2)
         _ -> (Sub l' r', env2)

  Mul l r ->
    let (l', env1) = constProp l env
        (r', env2) = constProp r env1
    in case (l', r') of
         (Const lv, Const rv) -> (Const (lv * rv), env2)
         (Const 0, _) -> (Const 0, env2)
         (_, Const 0) -> (Const 0, env2)
         (Const 1, r'') -> (r'', env2)
         (l'', Const 1) -> (l'', env2)
         _ -> (Mul l' r', env2)

  Div l r ->
    let (l', env1) = constProp l env
        (r', env2) = constProp r env1
    in case (l', r') of
         (Const lv, Const rv) | rv /= 0 -> (Const (lv / rv), env2)
         (_, Const 1) -> (l', env2)
         _ -> (Div l' r', env2)

  Neg v ->
    let (v', env1) = constProp v env
    in case v' of
         Const val -> (Const (-val), env1)
         Neg v'' -> (v'', env1)
         _ -> (Neg v', env1)

  Abs v ->
    let (v', env1) = constProp v env
    in case v' of
         Const val -> (Const (Prelude.abs val), env1)
         _ -> (Abs v', env1)

  Sin v ->
    let (v', env1) = constProp v env
    in case v' of
         Const val -> (Const (Prelude.sin val), env1)
         _ -> (Sin v', env1)

  Cos v ->
    let (v', env1) = constProp v env
    in case v' of
         Const val -> (Const (Prelude.cos val), env1)
         _ -> (Cos v', env1)

  Exp v ->
    let (v', env1) = constProp v env
    in case v' of
         Const val -> (Const (Prelude.exp val), env1)
         _ -> (Exp v', env1)

  Log v ->
    let (v', env1) = constProp v env
    in case v' of
         Const val | val > 0 -> (Const (Prelude.log val), env1)
         _ -> (Log v', env1)

  Sqrt v ->
    let (v', env1) = constProp v env
    in case v' of
         Const val | val >= 0 -> (Const (Prelude.sqrt val), env1)
         _ -> (Sqrt v', env1)

  Delay n v ->
    let (v', env1) = constProp v env
    in case v' of
         Const val -> (Const val, env1)
         _ -> (Delay n v', env1)

  Let name val body ->
    let (val', env1) = constProp val env
        env2 = case val' of
                 Const cv -> Map.insert name (toConstValue' cv) env1
                 _ -> env1
        (body', env3) = constProp (body (Var name)) env2
    in (body', env3)
    where
      toConstValue' :: NumType a => a -> ConstValue
      toConstValue' v = case typeTag (Proxy :: Proxy a) of
        DoubleT -> ConstDouble (realToFrac v)
        FloatT -> ConstFloat (realToFrac v)
        Int32T -> ConstInt (fromIntegral v)
        ComplexT -> case v of
          Complex r i -> ConstComplex (Complex (realToFrac r) (realToFrac i))

  FIR taps input ->
    let (input', env1) = constProp input env
        foldedTaps = foldTaps taps
    in case input' of
         Const val -> (Const (applyFIR foldedTaps val), env1)
         _ -> (FIR foldedTaps input', env1)
    where
      foldTaps :: [Double] -> [Double]
      foldTaps = filter (/= 0)
      
      applyFIR :: [Double] -> Double -> Double
      applyFIR ts v = sum (map (* v) ts)

  Output name expr ->
    let (expr', env1) = constProp expr env
    in (Output name expr', env1)

  other -> (other, env)

simplifyArithmetic :: DSP a -> DSP a
simplifyArithmetic dsp = case dsp of
  Add (Const 0) r -> simplifyArithmetic r
  Add l (Const 0) -> simplifyArithmetic l
  Sub l (Const 0) -> simplifyArithmetic l
  Sub (Const 0) r -> Neg (simplifyArithmetic r)
  Mul (Const 1) r -> simplifyArithmetic r
  Mul l (Const 1) -> simplifyArithmetic l
  Mul (Const 0) _ -> Const 0
  Mul _ (Const 0) -> Const 0
  Div l (Const 1) -> simplifyArithmetic l
  Neg (Neg v) -> simplifyArithmetic v
  Add l r -> Add (simplifyArithmetic l) (simplifyArithmetic r)
  Sub l r -> Sub (simplifyArithmetic l) (simplifyArithmetic r)
  Mul l r -> Mul (simplifyArithmetic l) (simplifyArithmetic r)
  Div l r -> Div (simplifyArithmetic l) (simplifyArithmetic r)
  Neg v -> Neg (simplifyArithmetic v)
  other -> other

algebraicSimplify :: DSP a -> DSP a
algebraicSimplify dsp = case dsp of
  Add x (Neg y) -> Sub x y
  Sub x (Neg y) -> Add x y
  Add (Mul a x) (Mul b y) | a == b -> Mul a (Add x y)
  Sub (Mul a x) (Mul b y) | a == b -> Mul a (Sub x y)
  Add (Mul a x) (Mul b x) -> Mul (Add a b) x
  Sub (Mul a x) (Mul b x) -> Mul (Sub a b) x
  Add x x -> Mul (Const 2) x
  Sub x x -> Const 0
  other -> other

fullConstProp :: NumType a => DSP a -> DSP a
fullConstProp = algebraicSimplify . simplifyArithmetic . constFold

optimizeConstProp :: NumType a => DSP a -> DSP a
optimizeConstProp dsp =
  let optimized = fullConstProp dsp
  in if optimized == dsp then optimized else optimizeConstProp optimized

countConstants :: DSP a -> Int
countConstants dsp = case dsp of
  Const _ -> 1
  Add l r -> countConstants l + countConstants r
  Sub l r -> countConstants l + countConstants r
  Mul l r -> countConstants l + countConstants r
  Div l r -> countConstants l + countConstants r
  Neg v -> countConstants v
  Abs v -> countConstants v
  Sin v -> countConstants v
  Cos v -> countConstants v
  Exp v -> countConstants v
  Log v -> countConstants v
  Sqrt v -> countConstants v
  Delay _ v -> countConstants v
  FIR _ v -> countConstants v
  Let _ v body -> countConstants v + countConstants (body (Var ""))
  Output _ v -> countConstants v
  _ -> 0

propagationStats :: NumType a => DSP a -> (Int, Int)
propagationStats dsp =
  let before = countConstants dsp
      optimized = optimizeConstProp dsp
      after = countConstants optimized
  in (before, after)
