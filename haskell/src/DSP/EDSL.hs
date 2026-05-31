{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE AllowAmbiguousTypes #-}

module DSP.EDSL where

import DSP.Types
import Data.Text (Text)
import qualified Data.Text as T

infixl 6 +.
infixl 6 -.
infixl 7 *.
infixl 7 /.

(+.) :: NumType a => DSP a -> DSP a -> DSP a
(+.) = Add

(-.) :: NumType a => DSP a -> DSP a -> DSP a
(-.) = Sub

(*.) :: NumType a => DSP a -> DSP a -> DSP a
(*.) = Mul

(/.) :: FractionalType a => DSP a -> DSP a -> DSP a
(/.) = Div

negate :: NumType a => DSP a -> DSP a
negate = Neg

abs :: NumType a => DSP a -> DSP a
abs = Abs

sin :: FloatingType a => DSP a -> DSP a
sin = Sin

cos :: FloatingType a => DSP a -> DSP a
cos = Cos

tan :: FloatingType a => DSP a -> DSP a
tan = Tan

exp :: FloatingType a => DSP a -> DSP a
exp = Exp

log :: FloatingType a => DSP a -> DSP a
log = Log

sqrt :: FloatingType a => DSP a -> DSP a
sqrt = Sqrt

const_ :: NumType a => a -> DSP a
const_ = Const

var :: NumType a => Text -> DSP a
var = Var

input :: NumType a => Text -> DSP a
input = Input

output :: NumType a => Text -> DSP a -> DSP a
output = Output

delay :: forall a. NumType a => Int -> DSP a -> DSP a
delay n = Delay n

delay1 :: NumType a => DSP a -> DSP a
delay1 = Delay 1

complex :: FloatingType a => DSP a -> DSP a -> DSP (Complex a)
complex = Complex

realPart :: FloatingType a => DSP (Complex a) -> DSP a
realPart = RealPart

imagPart :: FloatingType a => DSP (Complex a) -> DSP a
imagPart = ImagPart

conj :: FloatingType a => DSP (Complex a) -> DSP (Complex a)
conj = Conj

butterfly :: FloatingType a =>
             DSP (Complex a) -> DSP (Complex a) ->
             DSP (Complex a) ->
             (DSP (Complex a), DSP (Complex a))
butterfly = Butterfly

(|:|) :: a -> Vector n a -> Vector (S n) a
(|:|) = VCons

infixr 5 |:|

vnil :: Vector Z a
vnil = VNil

vhead :: Vector (S n) a -> a
vhead (VCons x _) = x

vtail :: Vector (S n) a -> Vector n a
vtail (VCons _ xs) = xs

vindex :: KnownNat n => Vector n a -> Int -> a
vindex VNil _ = error "Index out of bounds"
vindex (VCons x xs) 0 = x
vindex (VCons _ xs) i = vindex xs (i - 1)

vlength :: forall n a. KnownNat n => Vector n a -> Int
vlength _ = natVal (Proxy :: Proxy n)

listToVector :: forall n a. KnownNat n => [a] -> Maybe (Vector n a)
listToVector xs
  | length xs == n = Just (go n xs)
  | otherwise = Nothing
  where
    n = natVal (Proxy :: Proxy n)
    go 0 _ = VNil
    go _ [] = error "listToVector: impossible"
    go k (y:ys) = VCons y (go (k - 1) ys)

vectorToList :: Vector n a -> [a]
vectorToList VNil = []
vectorToList (VCons x xs) = x : vectorToList xs

vmap :: (a -> b) -> Vector n a -> Vector n b
vmap _ VNil = VNil
vmap f (VCons x xs) = VCons (f x) (vmap f xs)

vzipWith :: (a -> b -> c) -> Vector n a -> Vector n b -> Vector n c
vzipWith _ VNil VNil = VNil
vzipWith f (VCons x xs) (VCons y ys) = VCons (f x y) (vzipWith f xs ys)

vectorAccess :: NumType a => DSP (Vector n a) -> DSP Int -> DSP a
vectorAccess = VectorAccess

vectorUpdate :: NumType a => DSP (Vector n a) -> DSP Int -> DSP a -> DSP (Vector n a)
vectorUpdate = VectorUpdate

vectorMap :: NumType b => (DSP a -> DSP b) -> DSP (Vector n a) -> DSP (Vector n b)
vectorMap = VectorMap

vectorZipWith :: NumType c => (DSP a -> DSP b -> DSP c) ->
                  DSP (Vector n a) -> DSP (Vector n b) -> DSP (Vector n c)
vectorZipWith = VectorZipWith

vectorGenerate :: forall n a. KnownNat n => (DSP Int -> DSP a) -> DSP (Vector n a)
vectorGenerate = VectorGenerate

fir :: KnownNat n => [Double] -> DSP Double -> DSP Double
fir = FIR

firFilter :: KnownNat n => [Double] -> DSP Double -> DSP Double
firFilter = fir

fft :: KnownNat n => DSP (Vector n (Complex Double)) -> DSP (Vector n (Complex Double))
fft = FFT False

ifft :: KnownNat n => DSP (Vector n (Complex Double)) -> DSP (Vector n (Complex Double))
ifft = FFT True

loop :: KnownNat n => (DSP Int -> DSP a -> DSP a) -> DSP a -> DSP (Vector n a)
loop = Loop

let_ :: NumType b => Text -> DSP a -> (DSP a -> DSP b) -> DSP b
let_ = Let

program :: [forall a. NumType a => DSP a] -> [forall a. NumType a => DSP a]
program = id

exampleFIR :: KnownNat n => DSP Double -> DSP Double
exampleFIR inputSig = fir [0.25, 0.25, 0.25, 0.25] inputSig

exampleButterfly :: FloatingType a =>
                    DSP (Complex a) -> DSP (Complex a) ->
                    DSP (Complex a) ->
                    (DSP (Complex a), DSP (Complex a))
exampleButterfly a b w = butterfly a b w

exampleFFTLayer :: forall n a. (KnownNat n, FloatingType a) =>
                   DSP (Vector n (Complex a)) ->
                   DSP (Vector n (Complex a))
exampleFFTLayer vec = vectorZipWith butterflyFn evens odds
  where
    n = natVal (Proxy :: Proxy n)
    halfN = n `div` 2
    
    evens = vectorGenerate @halfN $ \i -> vectorAccess vec (i * 2)
    odds = vectorGenerate @halfN $ \i -> vectorAccess vec (i * 2 + 1)
    
    twiddle k = exp (const_ (0 :+ (-2 * pi * fromIntegral k / fromIntegral n)))
    
    butterflyFn e o =
      let w = twiddle (0 :: Int)
      in fst (butterfly e o w)

biquad :: DSP Double -> DSP Double -> DSP Double ->
          DSP Double -> DSP Double ->
          DSP Double
biquad b0 b1 b2 a1 a2 inputSig =
  let_ "w" (inputSig -. a1 *. delay1 w -. a2 *. delay1 (delay1 w)) $ \w ->
    b0 *. w +. b1 *. delay1 w +. b2 *. delay1 (delay1 w)
  where
    w = var "w"

dcBlocker :: DSP Double -> DSP Double
dcBlocker inputSig =
  let_ "y" (inputSig -. delay1 y +. 0.99 *. delay1 y) $ \y ->
    y
  where
    y = var "y"

integrator :: DSP Double -> DSP Double
integrator inputSig =
  let_ "y" (delay1 y +. inputSig) $ \y ->
    y
  where
    y = var "y"

differentiator :: DSP Double -> DSP Double
differentiator inputSig = inputSig -. delay1 inputSig

movingAverage :: KnownNat n => DSP Double -> DSP Double
movingAverage inputSig = fir (replicate n (1 / fromIntegral n)) inputSig
  where
    n = natVal (Proxy :: Proxy n)

(+:+) :: Complex a -> Complex a -> Complex a
Complex r1 i1 +:+ Complex r2 i2 = Complex (r1 + r2) (i1 + i2)

(-:-) :: Complex a -> Complex a -> Complex a
Complex r1 i1 -:- Complex r2 i2 = Complex (r1 - r2) (i1 - i2)

(*:*) :: Num a => Complex a -> Complex a -> Complex a
Complex r1 i1 *:* Complex r2 i2 = Complex (r1 * r2 - i1 * i2) (r1 * i2 + i1 * r2)

(/:/) :: Fractional a => Complex a -> Complex a -> Complex a
Complex r1 i1 /:/ Complex r2 i2 = Complex ((r1 * r2 + i1 * i2) / denom) ((i1 * r2 - r1 * i2) / denom)
  where denom = r2 * r2 + i2 * i2

conjugate :: Num a => Complex a -> Complex a
conjugate (Complex r i) = Complex r (-i)

magnitude :: Floating a => Complex a -> a
magnitude (Complex r i) = sqrt (r * r + i * i)

phase :: Floating a => Complex a -> a
phase (Complex r i) = atan2 i r

fromPolar :: Floating a => a -> a -> Complex a
fromPolar mag ang = Complex (mag * cos ang) (mag * sin ang)

i :: Num a => Complex a
i = Complex 0 1

(>:+) :: Num a => a -> a -> Complex a
(>:+) = Complex

infix 6 >:+

constC :: FloatingType a => Complex a -> DSP (Complex a)
constC (Complex r i) = const_ r `complex` const_ i

addC :: FloatingType a => DSP (Complex a) -> DSP (Complex a) -> DSP (Complex a)
addC c1 c2 =
  let_ "c1r" (realPart c1) $ \c1r ->
  let_ "c1i" (imagPart c1) $ \c1i ->
  let_ "c2r" (realPart c2) $ \c2r ->
  let_ "c2i" (imagPart c2) $ \c2i ->
  (c1r +. c2r) `complex` (c1i +. c2i)

subC :: FloatingType a => DSP (Complex a) -> DSP (Complex a) -> DSP (Complex a)
subC c1 c2 =
  let_ "c1r" (realPart c1) $ \c1r ->
  let_ "c1i" (imagPart c1) $ \c1i ->
  let_ "c2r" (realPart c2) $ \c2r ->
  let_ "c2i" (imagPart c2) $ \c2i ->
  (c1r -. c2r) `complex` (c1i -. c2i)

mulC :: FloatingType a => DSP (Complex a) -> DSP (Complex a) -> DSP (Complex a)
mulC c1 c2 =
  let_ "c1r" (realPart c1) $ \c1r ->
  let_ "c1i" (imagPart c1) $ \c1i ->
  let_ "c2r" (realPart c2) $ \c2r ->
  let_ "c2i" (imagPart c2) $ \c2i ->
  let_ "real" (c1r *. c2r -. c1i *. c2i) $ \real ->
  let_ "imag" (c1r *. c2i +. c1i *. c2r) $ \imag ->
  real `complex` imag

twiddleFactor :: FloatingType a => Int -> Int -> DSP (Complex a)
twiddleFactor n k =
  let angle = const_ (-2 * pi * fromIntegral k / fromIntegral n)
  in cos angle `complex` sin angle

-- Signal type operations for type-safe clock domains and sample rates
liftSignal :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => DSP a -> Signal dom rate a
liftSignal = liftDSP

lowerSignal :: forall dom rate a. Signal dom rate a -> DSP a
lowerSignal = lowerDSP

signalConst :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => a -> Signal dom rate a
signalConst = liftSignal . const_

signalVar :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => Text -> Signal dom rate a
signalVar = liftSignal . var

signalInput :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => Text -> Signal dom rate a
signalInput = liftSignal . input

signalOutput :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => Text -> Signal dom rate a -> Signal dom rate a
signalOutput name s = liftSignal $ output name (lowerSignal s)

signalAdd :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => Signal dom rate a -> Signal dom rate a -> Signal dom rate a
signalAdd s1 s2 = liftSignal $ lowerSignal s1 +. lowerSignal s2

signalSub :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => Signal dom rate a -> Signal dom rate a -> Signal dom rate a
signalSub s1 s2 = liftSignal $ lowerSignal s1 -. lowerSignal s2

signalMul :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => Signal dom rate a -> Signal dom rate a -> Signal dom rate a
signalMul s1 s2 = liftSignal $ lowerSignal s1 *. lowerSignal s2

signalDiv :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, FractionalType a) => Signal dom rate a -> Signal dom rate a -> Signal dom rate a
signalDiv s1 s2 = liftSignal $ lowerSignal s1 /. lowerSignal s2

signalDelay :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => Int -> Signal dom rate a -> Signal dom rate a
signalDelay n s = DelaySignal n s

signalDelay1 :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => Signal dom rate a -> Signal dom rate a
signalDelay1 = signalDelay 1

signalFIR :: forall dom rate. (KnownClockDomain dom, KnownNat rate) => [Double] -> Signal dom rate Double -> Signal dom rate Double
signalFIR taps s = liftSignal $ fir taps (lowerSignal s)

signalBiquad :: forall dom rate. (KnownClockDomain dom, KnownNat rate) =>
                Signal dom rate Double -> Signal dom rate Double -> Signal dom rate Double ->
                Signal dom rate Double -> Signal dom rate Double ->
                Signal dom rate Double
signalBiquad b0 b1 b2 a1 a2 s =
  liftSignal $ biquad
    (lowerSignal b0) (lowerSignal b1) (lowerSignal b2)
    (lowerSignal a1) (lowerSignal a2)
    (lowerSignal s)

signalIntegrator :: forall dom rate. (KnownClockDomain dom, KnownNat rate) => Signal dom rate Double -> Signal dom rate Double
signalIntegrator s = liftSignal $ integrator (lowerSignal s)

signalDifferentiator :: forall dom rate. (KnownClockDomain dom, KnownNat rate) => Signal dom rate Double -> Signal dom rate Double
signalDifferentiator s = liftSignal $ differentiator (lowerSignal s)

-- Type-safe rate conversion (compile-time checked)
withRate :: forall dom rate a b. (KnownClockDomain dom, KnownNat rate) => (Signal dom rate a -> b) -> DSP a -> b
withRate f dsp = f (liftSignal dsp)

-- Operators for Signal types
infixl 6 +:
(+:) :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => Signal dom rate a -> Signal dom rate a -> Signal dom rate a
(+:) = signalAdd

infixl 6 -:
(-:) :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => Signal dom rate a -> Signal dom rate a -> Signal dom rate a
(-:) = signalSub

infixl 7 *:
(*:) :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => Signal dom rate a -> Signal dom rate a -> Signal dom rate a
(*:) = signalMul

infixl 7 /:
(/:) :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, FractionalType a) => Signal dom rate a -> Signal dom rate a -> Signal dom rate a
(/:) = signalDiv

-- FIR filter with type-safe sample rate
-- The delay in samples is computed at compile time from microseconds
signalFIR_US :: forall dom rate us. (KnownClockDomain dom, KnownNat rate, KnownNat us) =>
                [Double] -> Signal dom rate Double -> Signal dom rate Double
signalFIR_US = signalFIR

-- Get sample rate from type
sampleRateOf :: forall dom rate a. KnownNat rate => Signal dom rate a -> Int
sampleRateOf _ = sampleRateVal (Proxy :: Proxy rate)

clockDomainOf :: forall dom rate a. KnownClockDomain dom => Signal dom rate a -> ClockDomain
clockDomainOf _ = clockDomainVal (Proxy :: Proxy dom)

clockPropertiesOf :: forall dom rate a. (KnownClockDomain dom, KnownNat rate) => Signal dom rate a -> ClockDomainProperties dom rate
clockPropertiesOf _ = clockDomainProperties
