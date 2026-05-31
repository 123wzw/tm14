{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module DSP.Optimizer.LoopUnroll where

import DSP.Types
import DSP.EDSL
import Data.Text (Text)
import qualified Data.Text as T
import Data.Proxy

defaultUnrollFactor :: Int
defaultUnrollFactor = 4

data RegisterPressureModel = RegisterPressureModel
  { maxFPRegisters :: Int
  , maxVectorRegisters :: Int
  , registersPerTap :: Int
  , registersPerDelay :: Int
  } deriving (Eq, Show)

defaultRegisterPressure :: RegisterPressureModel
defaultRegisterPressure = RegisterPressureModel
  { maxFPRegisters = 16
  , maxVectorRegisters = 8
  , registersPerTap = 1
  , registersPerDelay = 0
  }

calculateOptimalUnrollFactor :: Int -> RegisterPressureModel -> Int
calculateOptimalUnrollFactor tapCount model =
  let maxRegs = maxFPRegisters model
      regsPerIteration = registersPerTap model
      theoreticalMax = maxRegs `div` max 1 regsPerIteration
      powerOf2 = largestPowerOf2LessThan theoreticalMax
      constrainedByTaps = min powerOf2 tapCount
  in max 1 (min constrainedByTaps 16)
  where
    largestPowerOf2LessThan n
      | n <= 1 = 1
      | otherwise = 2 ^ (floor (logBase 2 (fromIntegral n)) :: Int)

maxDivisorLessThan :: Int -> Int -> Int
maxDivisorLessThan n limit =
  head [x | x <- [limit, limit-1..1], n `mod` x == 0]

optimalUnrollFactorForFIR :: [Double] -> Int
optimalUnrollFactorForFIR taps =
  let tapCount = length taps
      baseFactor = calculateOptimalUnrollFactor tapCount defaultRegisterPressure
      preferFullUnroll = tapCount <= 8
  in if preferFullUnroll
       then tapCount
       else maxDivisorLessThan tapCount baseFactor

unrollLoop :: KnownNat n => Int -> DSP a -> DSP a
unrollLoop factor dsp = case dsp of
  FIR taps input ->
    let optimalFactor = if factor <= 0
                          then optimalUnrollFactorForFIR taps
                          else factor
    in if length taps > optimalFactor
         then unrollFIR optimalFactor taps input
         else FIR taps input
  Loop body init ->
    unrollLoopBody factor body init
  other -> other

unrollFIR :: Int -> [Double] -> DSP Double -> DSP Double
unrollFIR factor taps input =
  let groups = splitIntoGroups factor taps
      processedGroups = map processGroup groups
  in foldr1 Add processedGroups
  where
    splitIntoGroups :: Int -> [a] -> [[a]]
    splitIntoGroups _ [] = []
    splitIntoGroups n xs = take n xs : splitIntoGroups n (drop n xs)
    
    processGroup :: [Double] -> DSP Double
    processGroup groupTaps =
      foldr (\(i, tap) acc ->
        let delayed = if i == 0
                        then input
                        else Delay i input
        in Add (Mul (Const tap) delayed) acc
      ) (Const 0) (zip [0..] groupTaps)

unrollLoopBody :: KnownNat n => Int ->
                  (DSP Int -> DSP a -> DSP a) ->
                  DSP a -> DSP a
unrollLoopBody factor body init =
  let n = natVal (Proxy :: Proxy n)
      iterations = min factor n
      remaining = n - iterations
  in if remaining <= 0
       then fullyUnroll n body init
       else partialUnroll iterations remaining body init

fullyUnroll :: Int -> (DSP Int -> DSP a -> DSP a) -> DSP a -> DSP a
fullyUnroll n body init =
  go 0 init
  where
    go i acc
      | i >= n = acc
      | otherwise =
          let next = body (Const i) acc
          in go (i + 1) next

partialUnroll :: Int -> Int ->
                 (DSP Int -> DSP a -> DSP a) ->
                 DSP a -> DSP a
partialUnroll unrollCount remaining body init =
  let unrolled = go 0 init unrollCount
  in Loop body unrolled
  where
    go i acc count
      | count <= 0 = acc
      | otherwise =
          let next = body (Const i) acc
          in go (i + 1) next (count - 1)

unrollFFT :: KnownNat n =>
             Bool -> DSP (Vector n (Complex Double)) ->
             DSP (Vector n (Complex Double))
unrollFFT inverse input =
  let n = natVal (Proxy :: Proxy n)
  in if n <= 16
       then unrollFFTFull n inverse input
       else FFT inverse input

unrollFFTFull :: Int -> Bool ->
                 DSP (Vector n (Complex Double)) ->
                 DSP (Vector n (Complex Double))
unrollFFTFull n inverse input =
  let stages = log2 n
  in foldl applyStage input [0..stages-1]
  where
    log2 1 = 0
    log2 m = 1 + log2 (m `div` 2)
    
    applyStage :: DSP (Vector n (Complex Double)) -> Int -> DSP (Vector n (Complex Double))
    applyStage vec stage =
      let butterflySize = 2 ^ (stage + 1)
          halfSize = butterflySize `div` 2
      in VectorGenerate (\i ->
           let idx = i `mod` halfSize
               group = i `div` butterflySize
               firstIdx = group * butterflySize + idx
               secondIdx = firstIdx + halfSize
               twiddle = twiddleFactor butterflySize (if inverse then -idx else idx)
               first = VectorAccess vec (Const firstIdx)
               second = VectorAccess vec (Const secondIdx)
               (out1, out2) = Butterfly first second twiddle
           in if i `mod` butterflySize < halfSize
                then out1
                else out2
         )

loopInvariantCodeMotion :: DSP a -> DSP a
loopInvariantCodeMotion dsp = case dsp of
  Loop body init ->
    let (invariants, newBody) = extractInvariants body
    in wrapWithLets invariants (Loop newBody init)
  other -> other
  where
    extractInvariants :: (DSP Int -> DSP a -> DSP a) ->
                        ([(Text, DSP Double)], DSP Int -> DSP a -> DSP a)
    extractInvariants f =
      let expr = f (Var "i") (Var "acc")
          (invariants, optimized) = go [] 0 expr
      in (invariants, \i acc -> substitute i acc optimized)
    
    go acc counter expr = case expr of
      Mul (Const c) v ->
        let name = T.pack $ "licm_" ++ show counter
            newExpr = Mul (Var name) v
        in go ((name, Const c) : acc) (counter + 1) newExpr
      other -> (acc, other)
    
    substitute i acc expr = case expr of
      Var "i" -> i
      Var "acc" -> acc
      Add l r -> Add (substitute i acc l) (substitute i acc r)
      Sub l r -> Sub (substitute i acc l) (substitute i acc r)
      Mul l r -> Mul (substitute i acc l) (substitute i acc r)
      Div l r -> Div (substitute i acc l) (substitute i acc r)
      other -> other
    
    wrapWithLets :: [(Text, DSP Double)] -> DSP a -> DSP a
    wrapWithLets [] expr = expr
    wrapWithLets ((name, val):rest) expr =
      Let name val (\_ -> wrapWithLets rest expr)

peepholeOptimize :: DSP a -> DSP a
peepholeOptimize dsp = case dsp of
  Add (Mul (Const a) x) (Mul (Const b) y) | a == b ->
    Mul (Const a) (Add x y)
  Sub (Mul (Const a) x) (Mul (Const b) y) | a == b ->
    Mul (Const a) (Sub x y)
  Add x x -> Mul (Const 2) x
  Mul (Const a) (Mul (Const b) x) -> Mul (Const (a * b)) x
  Add (Const a) (Add (Const b) x) -> Add (Const (a + b)) x
  Delay n (Delay m x) -> Delay (n + m) x
  Neg (Neg x) -> x
  other -> other

data UnrollConfig = UnrollConfig
  { unrollFactor :: Int
  , maxUnrollSize :: Int
  , enableLICM :: Bool
  , enablePeephole :: Bool
  } deriving (Eq, Show)

defaultUnrollConfig :: UnrollConfig
defaultUnrollConfig = UnrollConfig
  { unrollFactor = 4
  , maxUnrollSize = 16
  , enableLICM = True
  , enablePeephole = True
  }

optimizeLoopUnroll :: KnownNat n => UnrollConfig -> DSP a -> DSP a
optimizeLoopUnroll config dsp =
  let step1 = if enableLICM config then loopInvariantCodeMotion dsp else dsp
      factor = unrollFactor config
      useAutoFactor = factor <= 0
      step2 = if useAutoFactor
                then autoUnrollFIR step1
                else unrollLoop factor step1
      step3 = if enablePeephole config then peepholeOptimize step2 else step2
  in step3

autoUnrollFIR :: DSP a -> DSP a
autoUnrollFIR dsp = case dsp of
  FIR taps input ->
    let optimalFactor = optimalUnrollFactorForFIR taps
    in if length taps > optimalFactor
         then unrollFIR optimalFactor taps input
         else FIR taps input
  Add l r -> Add (autoUnrollFIR l) (autoUnrollFIR r)
  Sub l r -> Sub (autoUnrollFIR l) (autoUnrollFIR r)
  Mul l r -> Mul (autoUnrollFIR l) (autoUnrollFIR r)
  Div l r -> Div (autoUnrollFIR l) (autoUnrollFIR r)
  Neg v -> Neg (autoUnrollFIR v)
  Abs v -> Abs (autoUnrollFIR v)
  Delay n v -> Delay n (autoUnrollFIR v)
  Output name v -> Output name (autoUnrollFIR v)
  other -> other

getUnrollStats :: DSP a -> [(Text, Int, Int)]
getUnrollStats dsp = case dsp of
  FIR taps _ ->
    let tapCount = length taps
        optimal = optimalUnrollFactorForFIR taps
    in [("FIR", tapCount, optimal)]
  Add l r -> getUnrollStats l ++ getUnrollStats r
  Sub l r -> getUnrollStats l ++ getUnrollStats r
  Mul l r -> getUnrollStats l ++ getUnrollStats r
  Div l r -> getUnrollStats l ++ getUnrollStats r
  other -> []

countLoops :: DSP a -> Int
countLoops dsp = case dsp of
  FIR _ _ -> 1
  Loop _ _ -> 1
  Add l r -> countLoops l + countLoops r
  Sub l r -> countLoops l + countLoops r
  Mul l r -> countLoops l + countLoops r
  Div l r -> countLoops l + countLoops r
  Neg v -> countLoops v
  Abs v -> countLoops v
  Sin v -> countLoops v
  Cos v -> countLoops v
  Exp v -> countLoops v
  Log v -> countLoops v
  Sqrt v -> countLoops v
  Delay _ v -> countLoops v
  Let _ v body -> countLoops v + countLoops (body (Var ""))
  Output _ v -> countLoops v
  _ -> 0

unrollStats :: KnownNat n => UnrollConfig -> DSP a -> (Int, Int)
unrollStats config dsp =
  let before = countLoops dsp
      optimized = optimizeLoopUnroll config dsp
      after = countLoops optimized
  in (before, after)
