{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE RecordWildCards #-}

module DSP.Optimizer.Pipeline where

import DSP.Types
import DSP.EDSL
import DSP.TypeCheck
import DSP.CodeGen.LLVM
import DSP.Optimizer.Config
import DSP.Optimizer.ConstProp
import DSP.Optimizer.DCE
import DSP.Optimizer.LoopUnroll
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map as Map
import Data.Map (Map)
import Data.Maybe (fromMaybe)
import System.IO.Unsafe (unsafePerformIO)

data OptimizationLevel = O0 | O1 | O2 | O3
  deriving (Eq, Show, Ord, Enum)

data OptimizerConfig = OptimizerConfig
  { optLevel :: OptimizationLevel
  , yamlConfig :: Maybe OptimizerYAMLConfig
  , customPipeline :: Maybe PipelineConfig
  , enableConstProp :: Bool
  , enableDCE :: Bool
  , enableLoopUnroll :: Bool
  , enableCSE :: Bool
  , enableLICM :: Bool
  , unrollConfig :: UnrollConfig
  , maxIterations :: Int
  } deriving (Eq, Show)

defaultOptimizerConfig :: OptimizerConfig
defaultOptimizerConfig = OptimizerConfig
  { optLevel = O2
  , yamlConfig = Nothing
  , customPipeline = Nothing
  , enableConstProp = True
  , enableDCE = True
  , enableLoopUnroll = True
  , enableCSE = True
  , enableLICM = True
  , unrollConfig = defaultUnrollConfig
  , maxIterations = 5
  }

{-# NOINLINE globalOptimizerConfig #-}
globalOptimizerConfig :: OptimizerYAMLConfig
globalOptimizerConfig = unsafePerformIO $ do
  result <- loadOptimizerConfig "optimizer-config.yaml"
  case result of
    Left _ -> return defaultOptimizerConfig
    Right cfg -> return cfg

optimizationLevelConfig :: OptimizationLevel -> OptimizerConfig
optimizationLevelConfig O0 = defaultOptimizerConfig
  { optLevel = O0
  , enableConstProp = False
  , enableDCE = False
  , enableLoopUnroll = False
  , enableCSE = False
  , enableLICM = False
  }

optimizationLevelConfig O1 = defaultOptimizerConfig
  { optLevel = O1
  , enableConstProp = True
  , enableDCE = True
  , enableLoopUnroll = False
  , enableCSE = False
  , enableLICM = False
  }

optimizationLevelConfig O2 = defaultOptimizerConfig
  { optLevel = O2
  , enableConstProp = True
  , enableDCE = True
  , enableLoopUnroll = True
  , enableCSE = True
  , enableLICM = True
  , unrollConfig = defaultUnrollConfig { unrollFactor = 4 }
  }

optimizationLevelConfig O3 = defaultOptimizerConfig
  { optLevel = O3
  , enableConstProp = True
  , enableDCE = True
  , enableLoopUnroll = True
  , enableCSE = True
  , enableLICM = True
  , unrollConfig = defaultUnrollConfig { unrollFactor = 8, maxUnrollSize = 32 }
  , maxIterations = 10
  }

data OptimizationStats = OptimizationStats
  { constPropStats :: (Int, Int)
  , dceStats :: (Int, Int, Int, Int)
  , unrollStats :: (Int, Int)
  , passesRun :: [Text]
  , totalIterations :: Int
  , totalTimeMs :: Double
  } deriving (Eq, Show)

optimizePipeline :: forall a n. (NumType a, KnownNat n) =>
                    OptimizerConfig -> DSP a -> (DSP a, OptimizationStats)
optimizePipeline config dsp =
  case customPipeline config of
    Just pipeline -> runYAMLPipeline pipeline dsp
    Nothing -> runLegacyPipeline config dsp 1

runYAMLPipeline :: forall a n. (NumType a, KnownNat n) =>
                   PipelineConfig -> DSP a -> (DSP a, OptimizationStats)
runYAMLPipeline pipeline dsp =
  runYAMLIteration pipeline dsp 1 []

runYAMLIteration :: forall a n. (NumType a, KnownNat n) =>
                    PipelineConfig -> DSP a -> Int -> [Text] -> (DSP a, OptimizationStats)
runYAMLIteration pipeline dsp iteration passes =
  if iteration > pipelineMaxIterations pipeline
    then (dsp, OptimizationStats (0,0) (0,0,0,0) (0,0) (reverse passes) (iteration - 1) 0)
    else
      let (result, newPasses) = foldl runOnePass (dsp, passes) (pipelinePasses pipeline)
          passConfigs = pipelinePassConfigs pipeline
          unrollCfg = defaultUnrollConfig
      in if countNodes dsp == countNodes result && iteration > 1
           then (result, OptimizationStats (0,0) (0,0,0,0) (0,0) (reverse newPasses) (iteration - 1) 0)
           else runYAMLIteration pipeline result (iteration + 1) newPasses
  where
    runOnePass :: (DSP a, [Text]) -> OptimizationPass -> (DSP a, [Text])
    runOnePass (current, ps) pass =
      let passCfg = Map.findWithDefault (PassConfig True Map.empty) pass (pipelinePassConfigs pipeline)
          result = runPass pass passCfg (unrollConfig defaultOptimizerConfig) current
      in (result, passName pass : ps)

runLegacyPipeline :: forall a n. (NumType a, KnownNat n) =>
                     OptimizerConfig -> DSP a -> Int -> (DSP a, OptimizationStats)
runLegacyPipeline config dsp iteration =
  if iteration > maxIterations config
    then (dsp, OptimizationStats (0,0) (0,0,0,0) (0,0) [] (iteration - 1) 0)
    else
      let step1 = if enableConstProp config
                    then optimizeConstProp dsp
                    else dsp
          cpStats = if enableConstProp config
                      then propagationStats dsp
                      else (0, 0)
          
          step2 = if enableDCE config
                    then optimizeDCE step1
                    else step1
          dceStats' = if enableDCE config
                        then dceStats step1
                        else (0,0,0,0)
          
          step3 = if enableLoopUnroll config
                    then optimizeLoopUnroll (unrollConfig config) step2
                    else step2
          unrollStats' = if enableLoopUnroll config
                           then unrollStats (unrollConfig config) step2
                           else (0, 0)

          passes = [ passName PassConstProp | enableConstProp config ] ++
                   [ passName PassDCE | enableDCE config ] ++
                   [ passName PassLoopUnroll | enableLoopUnroll config ]
          
          stats = OptimizationStats cpStats dceStats' unrollStats' passes iteration 0
      in if countNodes dsp /= countNodes step3
           then runLegacyPipeline config step3 (iteration + 1)
           else (step3, stats)

optimizeO0 :: NumType a => DSP a -> DSP a
optimizeO0 = fst . runLegacyPipeline (optimizationLevelConfig O0) @_ @N256 1

optimizeO1 :: NumType a => DSP a -> DSP a
optimizeO1 = fst . runLegacyPipeline (optimizationLevelConfig O1) @_ @N256 1

optimizeO2 :: (NumType a, KnownNat n) => DSP a -> DSP a
optimizeO2 = fst . optimizePipeline (optimizationLevelConfig O2)

optimizeO3 :: (NumType a, KnownNat n) => DSP a -> DSP a
optimizeO3 = fst . optimizePipeline (optimizationLevelConfig O3)

fullOptimization :: (NumType a, KnownNat n) => DSP a -> DSP a
fullOptimization = optimizeO3

optimizeWithPipeline :: (NumType a, KnownNat n) => PipelineConfig -> DSP a -> DSP a
optimizeWithPipeline pipeline = fst . runYAMLPipeline pipeline

optimizeWithYAMLConfig :: (NumType a, KnownNat n) => 
                          OptimizerYAMLConfig -> GraphType -> DSP a -> (DSP a, OptimizationStats)
optimizeWithYAMLConfig yamlCfg graphType dsp =
  let pipeline = getPipelineForGraph yamlCfg graphType
  in runYAMLPipeline pipeline dsp

optimizeWithAutoPipeline :: (NumType a, KnownNat n) => 
                            DSPGraph -> DSP a -> (DSP a, OptimizationStats)
optimizeWithAutoPipeline graph dsp =
  let graphType = detectGraphType graph
      yamlCfg = globalOptimizerConfig
      pipeline = getPipelineForGraph yamlCfg graphType
  in runYAMLPipeline pipeline dsp

prettyPrintStats :: OptimizationStats -> String
prettyPrintStats stats =
  "Optimization Statistics:\n" ++
  "  Total Iterations: " ++ show (totalIterations stats) ++ "\n" ++
  "  Passes Run: " ++ show (passesRun stats) ++ "\n" ++
  "  Constant Propagation: " ++ show (fst $ constPropStats stats) ++ " -> " ++
  show (snd $ constPropStats stats) ++ " constants\n" ++
  "  Dead Code Elimination: " ++ show (fst' $ dceStats stats) ++ " -> " ++
  show (snd' $ dceStats stats) ++ " nodes, " ++
  show (thd' $ dceStats stats) ++ " -> " ++ show (fth' $ dceStats stats) ++ " lets\n" ++
  "  Loop Unrolling: " ++ show (fst $ unrollStats stats) ++ " -> " ++
  show (snd $ unrollStats stats) ++ " loops"
  where
    fst' (a, _, _, _) = a
    snd' (_, b, _, _) = b
    thd' (_, _, c, _) = c
    fth' (_, _, _, d) = d

optimizeAndReport :: (NumType a, KnownNat n) =>
                     OptimizerConfig -> DSP a -> IO (DSP a)
optimizeAndReport config dsp = do
  let (optimized, stats) = optimizePipeline config dsp
  putStrLn $ prettyPrintStats stats
  return optimized

data SomeOptimizedDSP = forall a. NumType a => SomeOptimizedDSP (DSP a)

optimizeGraph :: DSPGraph -> Either [Text] (SomeOptimizedDSP, OptimizationStats)
optimizeGraph graph =
  case typeCheckGraph graph of
    Left errs -> Left $ map (T.pack . prettyPrintError) errs
    Right (SomeDSP dsp) ->
      let (optimized, stats) = optimizeWithAutoPipeline @_ @N256 graph dsp
      in Right (SomeOptimizedDSP optimized, stats)

optimizeGraphWithConfig :: OptimizerYAMLConfig -> DSPGraph -> Either [Text] (SomeOptimizedDSP, OptimizationStats)
optimizeGraphWithConfig yamlCfg graph =
  case typeCheckGraph graph of
    Left errs -> Left $ map (T.pack . prettyPrintError) errs
    Right (SomeDSP dsp) ->
      let (optimized, stats) = optimizeWithYAMLConfig @_ @N256 yamlCfg (detectGraphType graph) dsp
      in Right (SomeOptimizedDSP optimized, stats)

optimizeGraphWithLevel :: OptimizationLevel -> DSPGraph -> Either [Text] (SomeOptimizedDSP, OptimizationStats)
optimizeGraphWithLevel level graph =
  case typeCheckGraph graph of
    Left errs -> Left $ map (T.pack . prettyPrintError) errs
    Right (SomeDSP dsp) ->
      let config = optimizationLevelConfig level
          (optimized, stats) = optimizePipeline @_ @N256 config dsp
      in Right (SomeOptimizedDSP optimized, stats)

compileOptimized :: DSPGraph -> Either [Text] (Text, OptimizationStats)
compileOptimized graph =
  case optimizeGraph graph of
    Left errs -> Left errs
    Right (SomeOptimizedDSP optimized, stats) ->
      case compileDSP "dsp_module" optimized of
        Left err -> Left [err]
        Right ir -> Right (ir, stats)

compileWithYAMLConfig :: OptimizerYAMLConfig -> DSPGraph -> Either [Text] (Text, OptimizationStats)
compileWithYAMLConfig yamlCfg graph =
  case optimizeGraphWithConfig yamlCfg graph of
    Left errs -> Left errs
    Right (SomeOptimizedDSP optimized, stats) ->
      case compileDSP "dsp_module" optimized of
        Left err -> Left [err]
        Right ir -> Right (ir, stats)
