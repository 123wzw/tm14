{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE FlexibleInstances #-}

module DSP.JSON where

import DSP.Types
import DSP.EDSL
import DSP.TypeCheck
import DSP.CodeGen.LLVM
import DSP.Optimizer.Pipeline
import Data.Text (Text)
import qualified Data.Text as T
import Data.Aeson
import Data.Aeson.Types
import qualified Data.Map as Map
import Control.Monad (mzero)

instance ToJSON DataType where
  toJSON FloatT = String "float"
  toJSON DoubleT = String "double"
  toJSON Int32T = String "int32"
  toJSON ComplexT = String "complex"

instance FromJSON DataType where
  parseJSON (String "float") = return FloatT
  parseJSON (String "double") = return DoubleT
  parseJSON (String "int32") = return Int32T
  parseJSON (String "complex") = return ComplexT
  parseJSON _ = mzero

instance ToJSON NodeId where
  toJSON (NodeId t) = String t

instance FromJSON NodeId where
  parseJSON (String t) = return (NodeId t)
  parseJSON _ = mzero

instance ToJSON PortId where
  toJSON (PortId (NodeId nid) port) =
    object [ "node" .= nid, "port" .= port ]

instance FromJSON PortId where
  parseJSON (Object v) = PortId
    <$> (NodeId <$> v .: "node")
    <*> v .: "port"
  parseJSON _ = mzero

instance ToJSON Connection where
  toJSON Connection{..} =
    object [ "from" .= connFrom, "to" .= connTo ]

instance FromJSON Connection where
  parseJSON (Object v) = Connection
    <$> v .: "from"
    <*> v .: "to"
  parseJSON _ = mzero

instance ToJSON GraphNode where
  toJSON GraphNode{..} =
    object
      [ "id" .= nodeId
      , "op" .= nodeOp
      , "type" .= nodeType
      , "inputs" .= toJSONInputs nodeInputs
      , "outputs" .= toJSONOutputs nodeOutputs
      , "params" .= object (map (\(k, v) -> k .= v) nodeParams)
      , "position" .= toJSONPos nodePosition
      ]
    where
      toJSONInputs :: [(Text, Maybe PortId)] -> Value
      toJSONInputs inputs = object $
        map (\(name, mbPort) ->
                name .= maybe Null toJSON mbPort) inputs
      
      toJSONOutputs :: [(Text, PortId)] -> Value
      toJSONOutputs outputs = object $
        map (\(name, port) -> name .= port) outputs
      
      toJSONPos :: (Double, Double) -> Value
      toJSONPos (x, y) = object [ "x" .= x, "y" .= y ]

instance FromJSON GraphNode where
  parseJSON (Object v) = do
    nodeId <- v .: "id"
    nodeOp <- v .: "op"
    nodeType <- v .: "type"
    inputsObj <- v .: "inputs"
    outputsObj <- v .: "outputs"
    paramsObj <- v .: "params"
    posObj <- v .: "position"
    
    nodeInputs <- parseInputs inputsObj
    nodeOutputs <- parseOutputs outputsObj
    nodeParams <- parseParams paramsObj
    nodePosition <- parsePos posObj
    
    return GraphNode{..}
    where
      parseInputs :: Value -> Parser [(Text, Maybe PortId)]
      parseInputs (Object o) = mapM (\(k, val) -> do
        mbPort <- case val of
          Null -> return Nothing
          _ -> Just <$> parseJSON val
        return (k, mbPort)) (Map.toList o)
      parseInputs _ = mzero
      
      parseOutputs :: Value -> Parser [(Text, PortId)]
      parseOutputs (Object o) = mapM (\(k, val) -> do
        port <- parseJSON val
        return (k, port)) (Map.toList o)
      parseOutputs _ = mzero
      
      parseParams :: Value -> Parser [(Text, Text)]
      parseParams (Object o) = mapM (\(k, val) -> do
        v <- parseJSON val
        return (k, v)) (Map.toList o)
      parseParams _ = mzero
      
      parsePos :: Value -> Parser (Double, Double)
      parsePos (Object o) = (,) <$> o .: "x" <*> o .: "y"
      parsePos _ = mzero
      
  parseJSON _ = mzero

instance ToJSON DSPGraph where
  toJSON DSPGraph{..} =
    object
      [ "nodes" .= graphNodes
      , "connections" .= graphConnections
      , "inputTypes" .= object (map (\(k, v) -> k .= v) graphInputTypes)
      , "outputTypes" .= object (map (\(k, v) -> k .= v) graphOutputTypes)
      ]

instance FromJSON DSPGraph where
  parseJSON (Object v) = do
    graphNodes <- v .: "nodes"
    graphConnections <- v .: "connections"
    inputTypesObj <- v .: "inputTypes"
    outputTypesObj <- v .: "outputTypes"
    
    graphInputTypes <- parseTypeMap inputTypesObj
    graphOutputTypes <- parseTypeMap outputTypesObj
    
    return DSPGraph{..}
    where
      parseTypeMap :: Value -> Parser [(Text, DataType)]
      parseTypeMap (Object o) = mapM (\(k, val) -> do
        dt <- parseJSON val
        return (k, dt)) (Map.toList o)
      parseTypeMap _ = mzero
  parseJSON _ = mzero

data CompileRequest = CompileRequest
  { reqGraph :: DSPGraph
  , reqOptLevel :: Maybe OptimizationLevel
  } deriving (Eq, Show)

instance FromJSON CompileRequest where
  parseJSON (Object v) = CompileRequest
    <$> v .: "graph"
    <*> v .:? "optLevel"
  parseJSON _ = mzero

instance ToJSON OptimizationLevel where
  toJSON O0 = String "O0"
  toJSON O1 = String "O1"
  toJSON O2 = String "O2"
  toJSON O3 = String "O3"

instance FromJSON OptimizationLevel where
  parseJSON (String "O0") = return O0
  parseJSON (String "O1") = return O1
  parseJSON (String "O2") = return O2
  parseJSON (String "O3") = return O3
  parseJSON _ = mzero

data CompileResponse = CompileResponse
  { resSuccess :: Bool
  , resLLVMIR :: Maybe Text
  , resError :: Maybe Text
  , resStats :: Maybe OptimizationStats
  } deriving (Eq, Show)

instance ToJSON CompileResponse where
  toJSON CompileResponse{..} =
    object $
      [ "success" .= resSuccess ] ++
      maybe [] (\ir -> [ "llvmIR" .= ir ]) resLLVMIR ++
      maybe [] (\err -> [ "error" .= err ]) resError ++
      maybe [] (\s -> [ "stats" .= toJSONStats s ]) resStats
    where
      toJSONStats :: OptimizationStats -> Value
      toJSONStats s = object
        [ "constProp" .= object
            [ "before" .= fst (constPropStats s)
            , "after" .= snd (constPropStats s)
            ]
        , "dce" .= object
            [ "nodesBefore" .= (\(a,_,_,_) -> a) (dceStats s)
            , "nodesAfter" .= (\(_,b,_,_) -> b) (dceStats s)
            , "letsBefore" .= (\(_,_,c,_) -> c) (dceStats s)
            , "letsAfter" .= (\(_,_,_,d) -> d) (dceStats s)
            ]
        , "unroll" .= object
            [ "before" .= fst (unrollStats s)
            , "after" .= snd (unrollStats s)
            ]
        , "iterations" .= totalIterations s
        ]

data CompileResult
  = CompileSuccess Text OptimizationStats
  | CompileError [Text]
  deriving (Eq, Show)

toResponse :: CompileResult -> CompileResponse
toResponse (CompileSuccess ir stats) = CompileResponse
  { resSuccess = True
  , resLLVMIR = Just ir
  , resError = Nothing
  , resStats = Just stats
  }
toResponse (CompileError errs) = CompileResponse
  { resSuccess = False
  , resLLVMIR = Nothing
  , resError = Just (T.unlines errs)
  , resStats = Nothing
  }

compileGraphWithConfig :: CompileRequest -> CompileResult
compileGraphWithConfig req =
  let optLevel = maybe O2 id (reqOptLevel req)
      config = optimizationLevelConfig optLevel
  in case typeCheckGraph (reqGraph req) of
       Left errs -> CompileError (map (T.pack . prettyPrintError) errs)
       Right (SomeDSP dsp) ->
         let (optimized, stats) = runOptimization @_ @N256 config dsp 1
         in case compileDSP "dsp_module" optimized of
              Left err -> CompileError [err]
              Right ir -> CompileSuccess ir stats

parseAndCompile :: Value -> Either String CompileResponse
parseAndCompile v =
  case parseEither parseJSON v of
    Left err -> Left err
    Right req -> Right $ toResponse (compileGraphWithConfig req)
