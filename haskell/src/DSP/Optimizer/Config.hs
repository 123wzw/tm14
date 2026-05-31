{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE OverloadedStrings #-}

module DSP.Optimizer.Config where

import DSP.Types
import DSP.Optimizer.ConstProp
import DSP.Optimizer.DCE
import DSP.Optimizer.LoopUnroll
import Data.Text (Text)
import qualified Data.Text as T
import Data.Yaml
import Data.Aeson.Types
import qualified Data.Map as Map
import Data.Map (Map)
import Control.Monad (when)

data OptimizationPass
  = PassConstProp
  | PassDCE
  | PassCSE
  | PassLoopUnroll
  | PassLICM
  | PassPeephole
  | PassSimplifyArithmetic
  | PassAlgebraicSimplify
  deriving (Eq, Show, Ord, Enum, Bounded)

data GraphType
  = GraphFIR
  | GraphFFT
  | GraphFeedback
  | GraphBiquad
  | GraphGeneric
  deriving (Eq, Show, Ord)

data PassConfig = PassConfig
  { passEnabled :: Bool
  , passOptions :: Map Text Value
  } deriving (Eq, Show)

data PipelineConfig = PipelineConfig
  { pipelineName :: Text
  , pipelineDescription :: Text
  , pipelinePasses :: [OptimizationPass]
  , pipelinePassConfigs :: Map OptimizationPass PassConfig
  , pipelineMaxIterations :: Int
  , pipelineConvergenceThreshold :: Int
  } deriving (Eq, Show)

data OptimizerYAMLConfig = OptimizerYAMLConfig
  { yamlDefaultPipeline :: Text
  , yamlPipelines :: Map Text PipelineConfig
  , yamlGraphTypePipelines :: Map GraphType Text
  } deriving (Eq, Show)

passName :: OptimizationPass -> Text
passName PassConstProp = "const-prop"
passName PassDCE = "dce"
passName PassCSE = "cse"
passName PassLoopUnroll = "loop-unroll"
passName PassLICM = "licm"
passName PassPeephole = "peephole"
passName PassSimplifyArithmetic = "simplify-arithmetic"
passName PassAlgebraicSimplify = "algebraic-simplify"

parsePassName :: Text -> Maybe OptimizationPass
parsePassName "const-prop" = Just PassConstProp
parsePassName "dce" = Just PassDCE
parsePassName "cse" = Just PassCSE
parsePassName "loop-unroll" = Just PassLoopUnroll
parsePassName "licm" = Just PassLICM
parsePassName "peephole" = Just PassPeephole
parsePassName "simplify-arithmetic" = Just PassSimplifyArithmetic
parsePassName "algebraic-simplify" = Just PassAlgebraicSimplify
parsePassName _ = Nothing

graphTypeName :: GraphType -> Text
graphTypeName GraphFIR = "fir"
graphTypeName GraphFFT = "fft"
graphTypeName GraphFeedback = "feedback"
graphTypeName GraphBiquad = "biquad"
graphTypeName GraphGeneric = "generic"

parseGraphType :: Text -> Maybe GraphType
parseGraphType "fir" = Just GraphFIR
parseGraphType "fft" = Just GraphFFT
parseGraphType "feedback" = Just GraphFeedback
parseGraphType "biquad" = Just GraphBiquad
parseGraphType "generic" = Just GraphGeneric
parseGraphType _ = Nothing

instance FromJSON OptimizationPass where
  parseJSON = withText "OptimizationPass" $ \t ->
    case parsePassName t of
      Just p -> return p
      Nothing -> fail $ "Unknown optimization pass: " ++ T.unpack t

instance ToJSON OptimizationPass where
  toJSON = String . passName

instance FromJSON GraphType where
  parseJSON = withText "GraphType" $ \t ->
    case parseGraphType t of
      Just g -> return g
      Nothing -> fail $ "Unknown graph type: " ++ T.unpack t

instance ToJSON GraphType where
  toJSON = String . graphTypeName

instance FromJSON PassConfig where
  parseJSON = withObject "PassConfig" $ \v -> PassConfig
    <$> v .:? "enabled" .!= True
    <*> v .:? "options" .!= Map.empty

instance ToJSON PassConfig where
  toJSON PassConfig{..} = object
    [ "enabled" .= passEnabled
    , "options" .= passOptions
    ]

instance FromJSON PipelineConfig where
  parseJSON = withObject "PipelineConfig" $ \v -> do
    name <- v .: "name"
    desc <- v .:? "description" .!= ""
    passes <- v .: "passes"
    passConfigs <- v .:? "pass-configs" .!= Map.empty
    maxIter <- v .:? "max-iterations" .!= 5
    convThreshold <- v .:? "convergence-threshold" .!= 1
    
    let allPasses = [minBound .. maxBound] :: [OptimizationPass]
        defaultConfigs = Map.fromList 
          [ (p, PassConfig True Map.empty) | p <- allPasses ]
        mergedConfigs = Map.union passConfigs defaultConfigs
    
    return $ PipelineConfig
      { pipelineName = name
      , pipelineDescription = desc
      , pipelinePasses = passes
      , pipelinePassConfigs = mergedConfigs
      , pipelineMaxIterations = maxIter
      , pipelineConvergenceThreshold = convThreshold
      }

instance ToJSON PipelineConfig where
  toJSON PipelineConfig{..} = object
    [ "name" .= pipelineName
    , "description" .= pipelineDescription
    , "passes" .= pipelinePasses
    , "pass-configs" .= pipelinePassConfigs
    , "max-iterations" .= pipelineMaxIterations
    , "convergence-threshold" .= pipelineConvergenceThreshold
    ]

instance FromJSON OptimizerYAMLConfig where
  parseJSON = withObject "OptimizerConfig" $ \v -> OptimizerYAMLConfig
    <$> v .:? "default-pipeline" .!= "O2"
    <*> v .: "pipelines"
    <*> v .:? "graph-type-pipelines" .!= Map.empty

instance ToJSON OptimizerYAMLConfig where
  toJSON OptimizerYAMLConfig{..} = object
    [ "default-pipeline" .= yamlDefaultPipeline
    , "pipelines" .= yamlPipelines
    , "graph-type-pipelines" .= yamlGraphTypePipelines
    ]

defaultOptimizerConfig :: OptimizerYAMLConfig
defaultOptimizerConfig = OptimizerYAMLConfig
  { yamlDefaultPipeline = "O2"
  , yamlPipelines = Map.fromList
      [ ("O0", o0Pipeline)
      , ("O1", o1Pipeline)
      , ("O2", o2Pipeline)
      , ("O3", o3Pipeline)
      , ("feedback-safe", feedbackSafePipeline)
      , ("fft-optimized", fftOptimizedPipeline)
      , ("fir-optimized", firOptimizedPipeline)
      ]
  , yamlGraphTypePipelines = Map.fromList
      [ (GraphFeedback, "feedback-safe")
      , (GraphFFT, "fft-optimized")
      , (GraphFIR, "fir-optimized")
      , (GraphBiquad, "O2")
      , (GraphGeneric, "O2")
      ]
  }

o0Pipeline :: PipelineConfig
o0Pipeline = PipelineConfig
  { pipelineName = "O0"
  , pipelineDescription = "No optimizations"
  , pipelinePasses = []
  , pipelinePassConfigs = Map.empty
  , pipelineMaxIterations = 0
  , pipelineConvergenceThreshold = 1
  }

o1Pipeline :: PipelineConfig
o1Pipeline = PipelineConfig
  { pipelineName = "O1"
  , pipelineDescription = "Basic optimizations: constant propagation and dead code elimination"
  , pipelinePasses = [PassConstProp, PassDCE]
  , pipelinePassConfigs = Map.empty
  , pipelineMaxIterations = 3
  , pipelineConvergenceThreshold = 1
  }

o2Pipeline :: PipelineConfig
o2Pipeline = PipelineConfig
  { pipelineName = "O2"
  , pipelineDescription = "Full optimizations: all passes enabled"
  , pipelinePasses = 
      [ PassSimplifyArithmetic
      , PassConstProp
      , PassAlgebraicSimplify
      , PassDCE
      , PassCSE
      , PassLICM
      , PassLoopUnroll
      , PassPeephole
      , PassDCE
      ]
  , pipelinePassConfigs = Map.fromList
      [ (PassLoopUnroll, PassConfig True (Map.fromList [("unroll-factor", Number 4)]))
      ]
  , pipelineMaxIterations = 5
  , pipelineConvergenceThreshold = 1
  }

o3Pipeline :: PipelineConfig
o3Pipeline = PipelineConfig
  { pipelineName = "O3"
  , pipelineDescription = "Aggressive optimizations: more iterations, larger unroll factor"
  , pipelinePasses = 
      [ PassSimplifyArithmetic
      , PassConstProp
      , PassAlgebraicSimplify
      , PassDCE
      , PassCSE
      , PassLICM
      , PassLoopUnroll
      , PassPeephole
      , PassConstProp
      , PassDCE
      , PassCSE
      ]
  , pipelinePassConfigs = Map.fromList
      [ (PassLoopUnroll, PassConfig True (Map.fromList 
          [ ("unroll-factor", Number 8)
          , ("max-unroll-size", Number 32)
          ]))
      ]
  , pipelineMaxIterations = 10
  , pipelineConvergenceThreshold = 1
  }

feedbackSafePipeline :: PipelineConfig
feedbackSafePipeline = PipelineConfig
  { pipelineName = "feedback-safe"
  , pipelineDescription = "Safe pipeline for graphs with feedback loops: avoid aggressive const prop"
  , pipelinePasses = 
      [ PassDCE
      , PassSimplifyArithmetic
      , PassPeephole
      , PassDCE
      ]
  , pipelinePassConfigs = Map.fromList
      [ (PassConstProp, PassConfig False Map.empty)
      ]
  , pipelineMaxIterations = 3
  , pipelineConvergenceThreshold = 1
  }

fftOptimizedPipeline :: PipelineConfig
fftOptimizedPipeline = PipelineConfig
  { pipelineName = "fft-optimized"
  , pipelineDescription = "Optimized for FFT: emphasize loop unrolling and peephole"
  , pipelinePasses = 
      [ PassSimplifyArithmetic
      , PassDCE
      , PassLoopUnroll
      , PassPeephole
      , PassAlgebraicSimplify
      , PassDCE
      , PassCSE
      ]
  , pipelinePassConfigs = Map.fromList
      [ (PassLoopUnroll, PassConfig True (Map.fromList [("unroll-factor", Number 16)]))
      ]
  , pipelineMaxIterations = 8
  , pipelineConvergenceThreshold = 1
  }

firOptimizedPipeline :: PipelineConfig
firOptimizedPipeline = PipelineConfig
  { pipelineName = "fir-optimized"
  , pipelineDescription = "Optimized for FIR filters: aggressive constant propagation and unrolling"
  , pipelinePasses = 
      [ PassConstProp
      , PassSimplifyArithmetic
      , PassLoopUnroll
      , PassCSE
      , PassAlgebraicSimplify
      , PassDCE
      , PassPeephole
      ]
  , pipelinePassConfigs = Map.fromList
      [ (PassLoopUnroll, PassConfig True (Map.fromList [("unroll-factor", Number 8)]))
      ]
  , pipelineMaxIterations = 6
  , pipelineConvergenceThreshold = 1
  }

loadOptimizerConfig :: FilePath -> IO (Either String OptimizerYAMLConfig)
loadOptimizerConfig path = do
  result <- decodeFileEither path
  return $ case result of
    Left err -> Left $ "Failed to parse optimizer config: " ++ show err
    Right cfg -> Right cfg

getPipelineForGraph :: OptimizerYAMLConfig -> GraphType -> PipelineConfig
getPipelineForGraph cfg graphType =
  let pipelineName = Map.findWithDefault (yamlDefaultPipeline cfg) graphType (yamlGraphTypePipelines cfg)
  in Map.findWithDefault o2Pipeline pipelineName (yamlPipelines cfg)

runPass :: forall a n. (NumType a, KnownNat n) => 
           OptimizationPass -> PassConfig -> UnrollConfig -> DSP a -> DSP a
runPass PassConstProp config _ dsp =
  if passEnabled config
    then optimizeConstProp dsp
    else dsp
runPass PassDCE config _ dsp =
  if passEnabled config
    then optimizeDCE dsp
    else dsp
runPass PassCSE config _ dsp =
  if passEnabled config
    then commonSubexpressionElimination dsp
    else dsp
runPass PassLoopUnroll config unrollCfg dsp =
  if passEnabled config
    then let factor = case Map.lookup "unroll-factor" (passOptions config) of
                        Just (Number f) -> round f
                        _ -> unrollFactor unrollCfg
             customCfg = unrollCfg { unrollFactor = factor }
         in optimizeLoopUnroll customCfg dsp
    else dsp
runPass PassLICM config _ dsp =
  if passEnabled config
    then loopInvariantCodeMotion dsp
    else dsp
runPass PassPeephole config _ dsp =
  if passEnabled config
    then peepholeOptimize dsp
    else dsp
runPass PassSimplifyArithmetic config _ dsp =
  if passEnabled config
    then simplifyArithmetic dsp
    else dsp
runPass PassAlgebraicSimplify config _ dsp =
  if passEnabled config
    then algebraicSimplify dsp
    else dsp

detectGraphType :: DSPGraph -> GraphType
detectGraphType graph =
  let ops = map nodeOp (graphNodes graph)
      hasDelay = any (== "delay") ops
      hasFeedback = hasDelay && length (filter (== "delay") ops) > 1
      hasFIR = any (== "fir") ops
      hasFFT = any (== "fft") ops
      hasBiquad = any (== "biquad") ops
  in case () of
       _ | hasFFT -> GraphFFT
         | hasFIR -> GraphFIR
         | hasBiquad -> GraphBiquad
         | hasFeedback -> GraphFeedback
         | otherwise -> GraphGeneric
