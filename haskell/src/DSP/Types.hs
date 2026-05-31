{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ConstraintKinds #-}

module DSP.Types where

import Data.Kind (Type, Constraint)
import Data.Text (Text)
import qualified Data.Text as T

data DataType = FloatT | DoubleT | Int32T | ComplexT
  deriving (Eq, Show, Ord)

data SignalType = Scalar | Vector Nat
  deriving (Eq, Show)

data Nat = Z | S Nat
  deriving (Eq, Show, Ord)

type family Add (n :: Nat) (m :: Nat) :: Nat where
  Add Z m = m
  Add (S n) m = S (Add n m)

type family Mul (n :: Nat) (m :: Nat) :: Nat where
  Mul Z m = Z
  Mul (S n) m = Add m (Mul n m)

type N1 = S Z
type N2 = S N1
type N4 = S (S (S (S Z)))
type N8 = Mul N4 N2
type N16 = Mul N8 N2
type N32 = Mul N16 N2
type N64 = Mul N32 N2
type N128 = Mul N64 N2
type N256 = Mul N128 N2
type N512 = Mul N256 N2
type N1024 = Mul N512 N2

class KnownNat (n :: Nat) where
  natVal :: proxy n -> Int

instance KnownNat Z where
  natVal _ = 0

instance KnownNat n => KnownNat (S n) where
  natVal _ = 1 + natVal (Proxy :: Proxy n)

data Proxy (a :: k) = Proxy

data DSP a where
  Const :: NumType a => a -> DSP a
  Var :: NumType a => Text -> DSP a
  Input :: NumType a => Text -> DSP a
  Output :: NumType a => Text -> DSP a -> DSP a
  
  Add :: NumType a => DSP a -> DSP a -> DSP a
  Sub :: NumType a => DSP a -> DSP a -> DSP a
  Mul :: NumType a => DSP a -> DSP a -> DSP a
  Div :: FractionalType a => DSP a -> DSP a -> DSP a
  Neg :: NumType a => DSP a -> DSP a
  Abs :: NumType a => DSP a -> DSP a
  
  Delay :: NumType a => Int -> DSP a -> DSP a

  DelaySignal :: (KnownClockDomain dom, KnownNat rate, NumType a) => 
                 Int -> Signal dom rate a -> Signal dom rate a
  
  Sin :: FloatingType a => DSP a -> DSP a
  Cos :: FloatingType a => DSP a -> DSP a
  Tan :: FloatingType a => DSP a -> DSP a
  Exp :: FloatingType a => DSP a -> DSP a
  Log :: FloatingType a => DSP a -> DSP a
  Sqrt :: FloatingType a => DSP a -> DSP a
  
  Complex :: FloatingType a => DSP a -> DSP a -> DSP (Complex a)
  RealPart :: FloatingType a => DSP (Complex a) -> DSP a
  ImagPart :: FloatingType a => DSP (Complex a) -> DSP a
  Conj :: FloatingType a => DSP (Complex a) -> DSP (Complex a)
  
  Butterfly :: FloatingType a => 
               DSP (Complex a) -> DSP (Complex a) -> 
               DSP (Complex a) -> 
               (DSP (Complex a), DSP (Complex a))
  
  VectorAccess :: NumType a => DSP (Vector n a) -> DSP Int -> DSP a
  VectorUpdate :: NumType a => DSP (Vector n a) -> DSP Int -> DSP a -> DSP (Vector n a)
  VectorMap :: NumType b => (DSP a -> DSP b) -> DSP (Vector n a) -> DSP (Vector n b)
  VectorZipWith :: NumType c => (DSP a -> DSP b -> DSP c) -> 
                   DSP (Vector n a) -> DSP (Vector n b) -> DSP (Vector n c)
  VectorGenerate :: KnownNat n => (DSP Int -> DSP a) -> DSP (Vector n a)
  
  FIR :: KnownNat n => [Double] -> DSP Double -> DSP Double
  
  FFT :: KnownNat n => Bool -> DSP (Vector n (Complex Double)) -> DSP (Vector n (Complex Double))
  
  Loop :: KnownNat n => 
          (DSP Int -> DSP a -> DSP a) -> 
          DSP a -> DSP (Vector n a)
  
  Let :: NumType b => Text -> DSP a -> (DSP a -> DSP b) -> DSP b

data family Vector (n :: Nat) (a :: Type) :: Type
data instance Vector Z a = VNil
data instance Vector (S n) a = VCons a (Vector n a)

data Complex a = Complex a a
  deriving (Eq, Show, Ord)

data ClockDomain = CD44k1 | CD48k | CD96k | CD192k | CD8k | CD16k | CD22k05 | CD32k
  deriving (Eq, Show, Ord)

class KnownClockDomain (dom :: ClockDomain) where
  clockDomainVal :: proxy dom -> ClockDomain
  clockDomainRate :: proxy dom -> Int

instance KnownClockDomain 'CD44k1 where
  clockDomainVal _ = CD44k1
  clockDomainRate _ = 44100

instance KnownClockDomain 'CD48k where
  clockDomainVal _ = CD48k
  clockDomainRate _ = 48000

instance KnownClockDomain 'CD96k where
  clockDomainVal _ = CD96k
  clockDomainRate _ = 96000

instance KnownClockDomain 'CD192k where
  clockDomainVal _ = CD192k
  clockDomainRate _ = 192000

instance KnownClockDomain 'CD8k where
  clockDomainVal _ = CD8k
  clockDomainRate _ = 8000

instance KnownClockDomain 'CD16k where
  clockDomainVal _ = CD16k
  clockDomainRate _ = 16000

instance KnownClockDomain 'CD22k05 where
  clockDomainVal _ = CD22k05
  clockDomainRate _ = 22050

instance KnownClockDomain 'CD32k where
  clockDomainVal _ = CD32k
  clockDomainRate _ = 32000

data Signal (dom :: ClockDomain) (rate :: Nat) (a :: Type) = Signal { unSignal :: DSP a }
  deriving (Eq, Show)

data SomeSignal = forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => SomeSignal (Signal dom rate a)

data SomeSignalDSP = forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => SomeSignalDSP (DSP (Signal dom rate a))

type family CompatibleClockDomains (d1 :: ClockDomain) (d2 :: ClockDomain) :: Constraint where
  CompatibleClockDomains d d = ()
  CompatibleClockDomains d1 d2 = TypeError 
    ( 'Text "Clock domain mismatch: " 
      ':<>: 'ShowType d1 
      ':<>: 'Text " vs " 
      ':<>: 'ShowType d2
    )

class KnownSampleRate (rate :: Nat) where
  sampleRateVal :: proxy rate -> Int

instance KnownNat rate => KnownSampleRate rate where
  sampleRateVal = natVal

type Signal44100 dom = Signal dom 44100
type Signal48000 dom = Signal dom 48000
type Signal96000 dom = Signal dom 96000
type Signal192000 dom = Signal dom 192000

type SignalCD48k = Signal 'CD48k 48000
type SignalCD44k1 = Signal 'CD44k1 44100
type SignalCD96k = Signal 'CD96k 96000
type SignalCD192k = Signal 'CD192k 192000

liftDSP :: forall dom rate a. (KnownClockDomain dom, KnownNat rate, NumType a) => DSP a -> Signal dom rate a
liftDSP = Signal

lowerDSP :: forall dom rate a. Signal dom rate a -> DSP a
lowerDSP (Signal dsp) = dsp

signalMap :: (DSP a -> DSP b) -> Signal dom rate a -> Signal dom rate b
signalMap f (Signal dsp) = Signal (f dsp)

signalZipWith :: (DSP a -> DSP b -> DSP c) -> Signal dom rate a -> Signal dom rate b -> Signal dom rate c
signalZipWith f (Signal x) (Signal y) = Signal (f x y)

unsafeCoerceSignalRate :: forall dom1 dom2 rate1 rate2 a. Signal dom1 rate1 a -> Signal dom2 rate2 a
unsafeCoerceSignalRate (Signal dsp) = Signal dsp

unsafeCoerceClockDomain :: forall dom1 dom2 rate a. Signal dom1 rate a -> Signal dom2 rate a
unsafeCoerceClockDomain (Signal dsp) = Signal dsp

class (Show a, Eq a, Ord a) => NumType a where
  typeTag :: proxy a -> DataType
  defaultValue :: a
  toLLVMType :: proxy a -> LLVMType

class NumType a => FractionalType a where
class FractionalType a => FloatingType a where

instance NumType Float where
  typeTag _ = FloatT
  defaultValue = 0.0
  toLLVMType _ = FloatType

instance NumType Double where
  typeTag _ = DoubleT
  defaultValue = 0.0
  toLLVMType _ = DoubleType

instance NumType Int where
  typeTag _ = Int32T
  defaultValue = 0
  toLLVMType _ = Int32Type

instance NumType Integer where
  typeTag _ = Int32T
  defaultValue = 0
  toLLVMType _ = Int32Type

instance FloatingType a => NumType (Complex a) where
  typeTag _ = ComplexT
  defaultValue = Complex defaultValue defaultValue
  toLLVMType _ = StructType [toLLVMType (Proxy :: Proxy a), toLLVMType (Proxy :: Proxy a)]

instance FractionalType Float where
instance FractionalType Double where

instance FloatingType Float where
instance FloatingType Double where

instance (KnownClockDomain dom, KnownNat rate, NumType a) => NumType (Signal dom rate a) where
  typeTag _ = typeTag (Proxy :: Proxy a)
  defaultValue = Signal (Const defaultValue)
  toLLVMType _ = toLLVMType (Proxy :: Proxy a)

instance (KnownClockDomain dom, KnownNat rate, FractionalType a) => FractionalType (Signal dom rate a) where
instance (KnownClockDomain dom, KnownNat rate, FloatingType a) => FloatingType (Signal dom rate a) where

type family CompatibleRates (r1 :: Nat) (r2 :: Nat) :: Constraint where
  CompatibleRates r r = ()
  CompatibleRates r1 r2 = TypeError 
    ( 'Text "Sample rate mismatch: " 
      ':<>: 'ShowType r1 
      ':<>: 'Text " vs " 
      ':<>: 'ShowType r2
    )

type family DelayInSamples (rate :: Nat) (seconds :: Nat) :: Nat where
  DelayInSamples rate seconds = Mul rate seconds `Div` 1000000

type family Div (n :: Nat) (m :: Nat) :: Nat where
  Div n m = Div' n m m

type family Div' (n :: Nat) (m :: Nat) (acc :: Nat) :: Nat where
  Div' Z m acc = Z
  Div' (S n) Z acc = S (Div' n acc acc)
  Div' (S n) (S m) acc = Div' n m acc

type family GCD (a :: Nat) (b :: Nat) :: Nat where
  GCD a Z = a
  GCD a b = GCD b (Mod a b)

type family Mod (a :: Nat) (b :: Nat) :: Nat where
  Mod a b = Mod' a b b

type family Mod' (a :: Nat) (b :: Nat) (acc :: Nat) :: Nat where
  Mod' Z b acc = Z
  Mod' (S a) Z acc = S (Mod' a acc acc)
  Mod' (S a) (S b) acc = Mod' a b acc

data ClockDomainProperties (dom :: ClockDomain) (rate :: Nat) = ClockDomainProperties
  { clockRate :: Int
  , clockPeriodNs :: Int
  , maxBufferSize :: Int
  , clockDomain :: ClockDomain
  }

clockDomainProperties :: forall dom rate. (KnownClockDomain dom, KnownNat rate) => 
                         ClockDomainProperties dom rate
clockDomainProperties = ClockDomainProperties
  { clockRate = clockDomainRate (Proxy :: Proxy dom)
  , clockPeriodNs = 1000000000 `div` clockDomainRate (Proxy :: Proxy dom)
  , maxBufferSize = clockDomainRate (Proxy :: Proxy dom) `div` 10
  , clockDomain = clockDomainVal (Proxy :: Proxy dom)
  }

data LLVMType
  = VoidType
  | FloatType
  | DoubleType
  | Int1Type
  | Int8Type
  | Int16Type
  | Int32Type
  | Int64Type
  | PointerType LLVMType
  | ArrayType Int LLVMType
  | VectorType Int LLVMType
  | StructType [LLVMType]
  | FunctionType LLVMType [LLVMType]
  deriving (Eq, Show)

data NodeId = NodeId Text
  deriving (Eq, Show, Ord)

data PortId = PortId NodeId Text
  deriving (Eq, Show, Ord)

data Connection = Connection
  { connFrom :: PortId
  , connTo :: PortId
  } deriving (Eq, Show)

data GraphNode = GraphNode
  { nodeId :: NodeId
  , nodeOp :: Text
  , nodeType :: DataType
  , nodeInputs :: [(Text, Maybe PortId)]
  , nodeOutputs :: [(Text, PortId)]
  , nodeParams :: [(Text, Text)]
  , nodePosition :: (Double, Double)
  } deriving (Eq, Show)

data DSPGraph = DSPGraph
  { graphNodes :: [GraphNode]
  , graphConnections :: [Connection]
  , graphInputTypes :: [(Text, DataType)]
  , graphOutputTypes :: [(Text, DataType)]
  } deriving (Eq, Show)

type family TypeEq (a :: k) (b :: k) :: Bool where
  TypeEq a a = 'True
  TypeEq a b = 'False

type family DelayTypeCheck (a :: k) (b :: k) :: Constraint where
  DelayTypeCheck a a = ()
  DelayTypeCheck a b = TypeError ('Text "Delay type mismatch: expected " ':<>: 'ShowType a ':<>: 'Text " but got " ':<>: 'ShowType b)

data TypeError (a :: ErrorMessage) where

data ErrorMessage
  = Text Symbol
  | a :<>: b
  | ShowType a

data Symbol

infixl 6 :<>:
