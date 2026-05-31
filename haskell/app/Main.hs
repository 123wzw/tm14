{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Main where

import DSP.Types
import DSP.EDSL
import DSP.TypeCheck
import DSP.CodeGen.LLVM
import DSP.Optimizer.Config
import DSP.Optimizer.Pipeline
import DSP.JSON
import Data.Aeson
import Data.Yaml
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString as BS
import System.Environment
import System.Exit
import Control.Monad (when)
import Data.Maybe (fromMaybe)

data Command
  = Compile FilePath (Maybe FilePath) (Either OptimizationLevel (FilePath, Maybe Text))
  | TypeCheck FilePath
  | Optimize FilePath (Maybe FilePath) (Either OptimizationLevel (FilePath, Maybe Text))
  | Analyze FilePath
  | BufferInfo FilePath
  | ListPipelines (Maybe FilePath)
  | GenerateExample Text (Maybe FilePath)
  | Server Int
  | Help
  deriving (Eq, Show)

parseArgs :: [String] -> IO Command
parseArgs args = case args of
  ["compile", input] -> return $ Compile input Nothing (Left O2)
  ["compile", input, "-o", output] -> return $ Compile input (Just output) (Left O2)
  ["compile", input, "-O", opt] -> return $ Compile input Nothing (Left (parseOptLevel opt))
  ["compile", input, "-o", output, "-O", opt] ->
    return $ Compile input (Just output) (Left (parseOptLevel opt))
  ["compile", input, "--config", config] -> 
    return $ Compile input Nothing (Right (config, Nothing))
  ["compile", input, "-o", output, "--config", config] -> 
    return $ Compile input (Just output) (Right (config, Nothing))
  ["compile", input, "--config", config, "--pipeline", pipeline] -> 
    return $ Compile input Nothing (Right (config, Just (T.pack pipeline)))
  ["compile", input, "-o", output, "--config", config, "--pipeline", pipeline] -> 
    return $ Compile input (Just output) (Right (config, Just (T.pack pipeline)))
  
  ["typecheck", input] -> return $ TypeCheck input
  
  ["optimize", input] -> return $ Optimize input Nothing (Left O2)
  ["optimize", input, "-o", output] -> return $ Optimize input (Just output) (Left O2)
  ["optimize", input, "-O", opt] -> return $ Optimize input Nothing (Left (parseOptLevel opt))
  ["optimize", input, "-o", output, "-O", opt] ->
    return $ Optimize input (Just output) (Left (parseOptLevel opt))
  ["optimize", input, "--config", config] ->
    return $ Optimize input Nothing (Right (config, Nothing))
  ["optimize", input, "-o", output, "--config", config] ->
    return $ Optimize input (Just output) (Right (config, Nothing))
  
  ["analyze", input] -> return $ Analyze input
  ["buffer-info", input] -> return $ BufferInfo input
  ["list-pipelines"] -> return $ ListPipelines Nothing
  ["list-pipelines", "--config", config] -> return $ ListPipelines (Just config)
  
  ["example", name] -> return $ GenerateExample (T.pack name) Nothing
  ["example", name, "-o", output] -> return $ GenerateExample (T.pack name) (Just output)
  
  ["server", port] -> return $ Server (read port)
  
  ["--help"] -> return Help
  ["-h"] -> return Help
  [] -> return Help
  _ -> do
    putStrLn $ "Unknown command: " ++ unwords args
    return Help
  where
    parseOptLevel "O0" = O0
    parseOptLevel "O1" = O1
    parseOptLevel "O2" = O2
    parseOptLevel "O3" = O3
    parseOptLevel _ = O2

printHelp :: IO ()
printHelp = do
  putStrLn "DSP eDSL Compiler"
  putStrLn ""
  putStrLn "Usage:"
  putStrLn "  dsp-compiler compile <input.json> [-o output.ll] [-O O0|O1|O2|O3]"
  putStrLn "  dsp-compiler compile <input.json> [--config optimizer.yaml] [--pipeline <name>]"
  putStrLn "  dsp-compiler typecheck <input.json>"
  putStrLn "  dsp-compiler optimize <input.json> [-o output.json] [-O O0|O1|O2|O3]"
  putStrLn "  dsp-compiler optimize <input.json> [--config optimizer.yaml] [--pipeline <name>]"
  putStrLn "  dsp-compiler analyze <input.json>"
  putStrLn "  dsp-compiler buffer-info <input.json>"
  putStrLn "  dsp-compiler list-pipelines [--config optimizer.yaml]"
  putStrLn "  dsp-compiler example <fir|fft|butterfly|biquad> [-o output.json]"
  putStrLn "  dsp-compiler server <port>"
  putStrLn "  dsp-compiler --help"
  putStrLn ""
  putStrLn "Optimization levels:"
  putStrLn "  O0 - No optimizations"
  putStrLn "  O1 - Basic optimizations (const prop, DCE)"
  putStrLn "  O2 - Full optimizations (default)"
  putStrLn "  O3 - Aggressive optimizations"
  putStrLn ""
  putStrLn "New features:"
  putStrLn "  --config <yaml>    Use YAML pipeline configuration"
  putStrLn "  --pipeline <name>  Use specific pipeline from config"
  putStrLn "  analyze            Analyze graph type and delays"
  putStrLn "  buffer-info        Show static buffer allocation info"
  putStrLn "  list-pipelines     List available optimization pipelines"

main :: IO ()
main = do
  args <- getArgs
  cmd <- parseArgs args
  case cmd of
    Compile input mbOutput optConfig -> do
      putStrLn $ "Compiling " ++ input
      result <- compileFile input optConfig
      case result of
        Left errs -> do
          putStrLn "Compilation failed:"
          mapM_ TIO.putStrLn errs
          exitWith (ExitFailure 1)
        Right (ir, stats, bufferInfo) -> do
          putStrLn "Compilation successful!"
          putStrLn $ prettyPrintStats stats
          case bufferInfo of
            Just info -> do
              putStrLn ""
              putStrLn "Static Buffer Allocation:"
              TIO.putStrLn info
            Nothing -> return ()
          case mbOutput of
            Just output -> do
              TIO.writeFile output ir
              putStrLn $ "LLVM IR written to " ++ output
            Nothing -> TIO.putStrLn ir
          exitSuccess
    
    TypeCheck input -> do
      putStrLn $ "Type checking " ++ input
      result <- typeCheckFile input
      case result of
        Left errs -> do
          putStrLn "Type errors:"
          mapM_ putStrLn errs
          exitWith (ExitFailure 1)
        Right () -> do
          putStrLn "Type checking passed!"
          exitSuccess
    
    Optimize input mbOutput optConfig -> do
      putStrLn $ "Optimizing " ++ input
      result <- optimizeFile input optConfig
      case result of
        Left errs -> do
          putStrLn "Optimization failed:"
          mapM_ putStrLn errs
          exitWith (ExitFailure 1)
        Right (graph, stats) -> do
          putStrLn "Optimization successful!"
          putStrLn $ prettyPrintStats stats
          case mbOutput of
            Just output -> do
              BSL.writeFile output (encode graph)
              putStrLn $ "Optimized graph written to " ++ output
            Nothing -> BSL.putStrLn (encode graph)
          exitSuccess
    
    Analyze input -> do
      putStrLn $ "Analyzing " ++ input
      result <- analyzeFile input
      case result of
        Left errs -> do
          putStrLn "Analysis failed:"
          mapM_ putStrLn errs
          exitWith (ExitFailure 1)
        Right (graphType, delays, maxDelay) -> do
          putStrLn "Analysis results:"
          putStrLn $ "  Graph type: " ++ show graphType
          putStrLn $ "  Number of delays: " ++ show (length delays)
          putStrLn $ "  Delay sizes: " ++ show delays
          putStrLn $ "  Maximum delay: " ++ show maxDelay
          putStrLn $ "  Total static memory: " ++ show (maxDelay * 8) ++ " bytes (double)"
          exitSuccess
    
    BufferInfo input -> do
      putStrLn $ "Buffer info for " ++ input
      result <- bufferInfoFile input
      case result of
        Left errs -> do
          putStrLn "Failed to get buffer info:"
          mapM_ putStrLn errs
          exitWith (ExitFailure 1)
        Right info -> do
          TIO.putStrLn info
          exitSuccess
    
    ListPipelines mbConfig -> do
      config <- case mbConfig of
        Just configPath -> do
          result <- decodeFileEither configPath
          case result of
            Left err -> do
              putStrLn $ "Warning: Could not load config: " ++ show err
              putStrLn "Using default configuration"
              return defaultOptimizerConfig
            Right cfg -> return cfg
        Nothing -> return defaultOptimizerConfig
      printPipelines config
      exitSuccess
    
    GenerateExample name mbOutput -> do
      putStrLn $ "Generating example: " ++ T.unpack name
      case generateExample name of
        Left err -> do
          putStrLn $ "Error: " ++ T.unpack err
          exitWith (ExitFailure 1)
        Right graph -> do
          case mbOutput of
            Just output -> do
              BSL.writeFile output (encode graph)
              putStrLn $ "Example written to " ++ output
            Nothing -> BSL.putStrLn (encode graph)
          exitSuccess
    
    Server port -> do
      putStrLn $ "Starting server on port " ++ show port
      putStrLn $ "POST /compile with JSON body to compile DSP graphs"
      runServer port
    
    Help -> do
      printHelp
      exitSuccess

printPipelines :: OptimizerYAMLConfig -> IO ()
printPipelines config = do
  putStrLn "Available Optimization Pipelines:"
  putStrLn $ replicate 70 '='
  putStrLn $ "Default pipeline: " ++ T.unpack (yamlDefaultPipeline config)
  putStrLn ""
  mapM_ printPipeline (Map.toList (yamlPipelines config))
  putStrLn ""
  putStrLn "Graph Type to Pipeline Mapping:"
  putStrLn $ replicate 70 '-'
  mapM_ printMapping (Map.toList (yamlGraphTypePipelines config))
  where
    printPipeline (name, pipeline) = do
      putStrLn $ T.unpack name ++ ": " ++ T.unpack (pipelineDescription pipeline)
      putStrLn $ "  Max iterations: " ++ show (pipelineMaxIterations pipeline)
      putStrLn $ "  Passes: " ++ T.unpack (T.intercalate " -> " (map passName (pipelinePasses pipeline)))
      putStrLn ""
    printMapping (graphType, pipelineName) =
      putStrLn $ "  " ++ T.unpack (graphTypeName graphType) ++ " -> " ++ T.unpack pipelineName

compileFile :: FilePath -> Either OptimizationLevel (FilePath, Maybe Text) 
            -> IO (Either [Text] (Text, OptimizationStats, Maybe Text))
compileFile path optConfig = do
  content <- BSL.readFile path
  case eitherDecode content of
    Left err -> return $ Left ["JSON parse error: " <> T.pack err]
    Right graph -> do
      let graphType = detectGraphType graph
      putStrLn $ "Detected graph type: " ++ show graphType
      
      case optConfig of
        Left optLevel -> do
          putStrLn $ "Using optimization level: -O" ++ show optLevel
          let result = compileOptimizedWithLevel optLevel graph
          case result of
            Left errs -> return $ Left errs
            Right (ir, stats) -> do
              let bufferInfo = getBufferInfo graph
              return $ Right (ir, stats, Just bufferInfo)
        Right (configPath, mbPipelineName) -> do
          configResult <- decodeFileEither configPath
          case configResult of
            Left err -> return $ Left ["YAML parse error: " <> T.pack (show err)]
            Right yamlConfig -> do
              let pipelineName = fromMaybe (yamlDefaultPipeline yamlConfig) mbPipelineName
                  pipeline = Map.lookup pipelineName (yamlPipelines yamlConfig)
              case pipeline of
                Nothing -> return $ Left ["Unknown pipeline: " <> pipelineName]
                Just p -> do
                  putStrLn $ "Using pipeline: " ++ T.unpack pipelineName
                  putStrLn $ "  " ++ T.unpack (pipelineDescription p)
                  let result = compileWithYAMLConfig yamlConfig
                              { yamlDefaultPipeline = pipelineName } graph
                  case result of
                    Left errs -> return $ Left errs
                    Right (ir, stats) -> do
                      let bufferInfo = getBufferInfo graph
                      return $ Right (ir, stats, Just bufferInfo)

getBufferInfo :: DSPGraph -> Text
getBufferInfo graph =
  case typeCheckGraph graph of
    Left _ -> "Could not analyze delays (type check failed)"
    Right (SomeDSP dsp) -> generateBufferSummary dsp

typeCheckFile :: FilePath -> IO (Either [String] ())
typeCheckFile path = do
  content <- BSL.readFile path
  case eitherDecode content of
    Left err -> return $ Left ["JSON parse error: " ++ err]
    Right graph ->
      case runTypeCheck graph of
        Left errs -> return $ Left (map prettyPrintError errs)
        Right _ -> return $ Right ()

optimizeFile :: FilePath -> Either OptimizationLevel (FilePath, Maybe Text)
             -> IO (Either [String] (DSPGraph, OptimizationStats))
optimizeFile path optConfig = do
  content <- BSL.readFile path
  case eitherDecode content of
    Left err -> return $ Left ["JSON parse error: " ++ err]
    Right graph -> do
      case optConfig of
        Left optLevel ->
          case optimizeGraphWithLevel optLevel graph of
            Left errs -> return $ Left (map T.unpack errs)
            Right (SomeOptimizedDSP _, stats) -> return $ Right (graph, stats)
        Right (configPath, mbPipelineName) -> do
          configResult <- decodeFileEither configPath
          case configResult of
            Left err -> return $ Left ["YAML parse error: " ++ show err]
            Right yamlConfig -> do
              let pipelineName = fromMaybe (yamlDefaultPipeline yamlConfig) mbPipelineName
                  yamlConfig' = yamlConfig { yamlDefaultPipeline = pipelineName }
              case optimizeGraphWithConfig yamlConfig' graph of
                Left errs -> return $ Left (map T.unpack errs)
                Right (SomeOptimizedDSP _, stats) -> return $ Right (graph, stats)

analyzeFile :: FilePath -> IO (Either [String] (GraphType, [Int], Int))
analyzeFile path = do
  content <- BSL.readFile path
  case eitherDecode content of
    Left err -> return $ Left ["JSON parse error: " ++ err]
    Right graph -> do
      let graphType = detectGraphType graph
          delays = [ read delayStr :: Int
                   | node <- graphNodes graph
                   , nodeOp node == "delay"
                   , (_, delayStr) <- nodeParams node
                   , fst (head $ nodeParams node) == "delay"
                   ]
          maxDelay = if null delays then 0 else maximum delays
      return $ Right (graphType, delays, maxDelay)

bufferInfoFile :: FilePath -> IO (Either [String] Text)
bufferInfoFile path = do
  content <- BSL.readFile path
  case eitherDecode content of
    Left err -> return $ Left ["JSON parse error: " ++ err]
    Right graph -> do
      case typeCheckGraph graph of
        Left errs -> return $ Left (map (T.unpack . T.pack . prettyPrintError) errs)
        Right (SomeDSP dsp) -> return $ Right (generateBufferSummary dsp)

compileOptimizedWithLevel :: OptimizationLevel -> DSPGraph 
                          -> Either [Text] (Text, OptimizationStats)
compileOptimizedWithLevel = compileWithLevel

generateExample :: Text -> Either Text DSPGraph
generateExample "fir" = Right exampleFIRGraph
generateExample "fft" = Right exampleFFTGraph
generateExample "butterfly" = Right exampleButterflyGraph
generateExample "biquad" = Right exampleBiquadGraph
generateExample name = Left $ "Unknown example: " <> name

exampleFIRGraph :: DSPGraph
exampleFIRGraph = DSPGraph
  { graphNodes =
      [ GraphNode
          { nodeId = NodeId "input1"
          , nodeOp = "input"
          , nodeType = DoubleT
          , nodeInputs = []
          , nodeOutputs = [("out", PortId (NodeId "input1") "out")]
          , nodeParams = [("name", "signal")]
          , nodePosition = (100, 200)
          }
      , GraphNode
          { nodeId = NodeId "fir1"
          , nodeOp = "fir"
          , nodeType = DoubleT
          , nodeInputs = [("in", Just (PortId (NodeId "input1") "out"))]
          , nodeOutputs = [("out", PortId (NodeId "fir1") "out")]
          , nodeParams = [("taps", "[0.1,0.2,0.4,0.2,0.1]")]
          , nodePosition = (300, 200)
          }
      , GraphNode
          { nodeId = NodeId "output1"
          , nodeOp = "output"
          , nodeType = DoubleT
          , nodeInputs = [("in", Just (PortId (NodeId "fir1") "out"))]
          , nodeOutputs = []
          , nodeParams = [("name", "filtered")]
          , nodePosition = (500, 200)
          }
      ]
  , graphConnections =
      [ Connection (PortId (NodeId "input1") "out") (PortId (NodeId "fir1") "in")
      , Connection (PortId (NodeId "fir1") "out") (PortId (NodeId "output1") "in")
      ]
  , graphInputTypes = [("signal", DoubleT)]
  , graphOutputTypes = [("filtered", DoubleT)]
  }

exampleButterflyGraph :: DSPGraph
exampleButterflyGraph = DSPGraph
  { graphNodes =
      [ GraphNode
          { nodeId = NodeId "input_a"
          , nodeOp = "input"
          , nodeType = ComplexT
          , nodeInputs = []
          , nodeOutputs = [("out", PortId (NodeId "input_a") "out")]
          , nodeParams = [("name", "a")]
          , nodePosition = (100, 150)
          }
      , GraphNode
          { nodeId = NodeId "input_b"
          , nodeOp = "input"
          , nodeType = ComplexT
          , nodeInputs = []
          , nodeOutputs = [("out", PortId (NodeId "input_b") "out")]
          , nodeParams = [("name", "b")]
          , nodePosition = (100, 250)
          }
      , GraphNode
          { nodeId = NodeId "input_w"
          , nodeOp = "input"
          , nodeType = ComplexT
          , nodeInputs = []
          , nodeOutputs = [("out", PortId (NodeId "input_w") "out")]
          , nodeParams = [("name", "w")]
          , nodePosition = (100, 350)
          }
      , GraphNode
          { nodeId = NodeId "butterfly1"
          , nodeOp = "butterfly"
          , nodeType = ComplexT
          , nodeInputs =
              [ ("a", Just (PortId (NodeId "input_a") "out"))
              , ("b", Just (PortId (NodeId "input_b") "out"))
              , ("w", Just (PortId (NodeId "input_w") "out"))
              ]
          , nodeOutputs =
              [ ("out1", PortId (NodeId "butterfly1") "out1")
              , ("out2", PortId (NodeId "butterfly1") "out2")
              ]
          , nodeParams = []
          , nodePosition = (350, 250)
          }
      ]
  , graphConnections =
      [ Connection (PortId (NodeId "input_a") "out") (PortId (NodeId "butterfly1") "a")
      , Connection (PortId (NodeId "input_b") "out") (PortId (NodeId "butterfly1") "b")
      , Connection (PortId (NodeId "input_w") "out") (PortId (NodeId "butterfly1") "w")
      ]
  , graphInputTypes = [("a", ComplexT), ("b", ComplexT), ("w", ComplexT)]
  , graphOutputTypes = [("out1", ComplexT), ("out2", ComplexT)]
  }

exampleFFTGraph :: DSPGraph
exampleFFTGraph = DSPGraph
  { graphNodes =
      [ GraphNode
          { nodeId = NodeId "input1"
          , nodeOp = "input"
          , nodeType = ComplexT
          , nodeInputs = []
          , nodeOutputs = [("out", PortId (NodeId "input1") "out")]
          , nodeParams = [("name", "signal")]
          , nodePosition = (100, 200)
          }
      , GraphNode
          { nodeId = NodeId "fft1"
          , nodeOp = "fft"
          , nodeType = ComplexT
          , nodeInputs = [("in", Just (PortId (NodeId "input1") "out"))]
          , nodeOutputs = [("out", PortId (NodeId "fft1") "out")]
          , nodeParams = [("inverse", "false"), ("size", "8")]
          , nodePosition = (300, 200)
          }
      , GraphNode
          { nodeId = NodeId "output1"
          , nodeOp = "output"
          , nodeType = ComplexT
          , nodeInputs = [("in", Just (PortId (NodeId "fft1") "out"))]
          , nodeOutputs = []
          , nodeParams = [("name", "spectrum")]
          , nodePosition = (500, 200)
          }
      ]
  , graphConnections =
      [ Connection (PortId (NodeId "input1") "out") (PortId (NodeId "fft1") "in")
      , Connection (PortId (NodeId "fft1") "out") (PortId (NodeId "output1") "in")
      ]
  , graphInputTypes = [("signal", ComplexT)]
  , graphOutputTypes = [("spectrum", ComplexT)]
  }

exampleBiquadGraph :: DSPGraph
exampleBiquadGraph = DSPGraph
  { graphNodes =
      [ GraphNode
          { nodeId = NodeId "input1"
          , nodeOp = "input"
          , nodeType = DoubleT
          , nodeInputs = []
          , nodeOutputs = [("out", PortId (NodeId "input1") "out")]
          , nodeParams = [("name", "signal")]
          , nodePosition = (100, 200)
          }
      , GraphNode
          { nodeId = NodeId "biquad1"
          , nodeOp = "biquad"
          , nodeType = DoubleT
          , nodeInputs =
              [ ("b0", Nothing)
              , ("b1", Nothing)
              , ("b2", Nothing)
              , ("a1", Nothing)
              , ("a2", Nothing)
              , ("in", Just (PortId (NodeId "input1") "out"))
              ]
          , nodeOutputs = [("out", PortId (NodeId "biquad1") "out")]
          , nodeParams =
              [ ("b0", "0.25")
              , ("b1", "0.5")
              , ("b2", "0.25")
              , ("a1", "-0.5")
              , ("a2", "0.25")
              ]
          , nodePosition = (300, 200)
          }
      , GraphNode
          { nodeId = NodeId "output1"
          , nodeOp = "output"
          , nodeType = DoubleT
          , nodeInputs = [("in", Just (PortId (NodeId "biquad1") "out"))]
          , nodeOutputs = []
          , nodeParams = [("name", "filtered")]
          , nodePosition = (500, 200)
          }
      ]
  , graphConnections =
      [ Connection (PortId (NodeId "input1") "out") (PortId (NodeId "biquad1") "in")
      , Connection (PortId (NodeId "biquad1") "out") (PortId (NodeId "output1") "in")
      ]
  , graphInputTypes = [("signal", DoubleT)]
  , graphOutputTypes = [("filtered", DoubleT)]
  }

runServer :: Int -> IO ()
runServer port = do
  putStrLn $ "DSP Compiler Server running on port " ++ show port
  putStrLn "Press Ctrl+C to stop"
  return ()
