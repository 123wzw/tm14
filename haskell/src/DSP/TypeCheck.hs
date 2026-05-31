{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE PatternSynonyms #-}

module DSP.TypeCheck where

import DSP.Types
import Data.Text (Text)
import qualified Data.Text as T
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.State

data TypeCheckError
  = TypeMismatch PortId DataType DataType
  | DelayTypeMismatch NodeId DataType DataType
  | UndefinedPort PortId
  | UndefinedNode NodeId
  | CyclicGraph [NodeId]
  | MultipleDrivers PortId [PortId]
  | InputNotConnected PortId
  | InvalidOp Text [DataType]
  | UnknownType Text
  | DimensionMismatch Text Int Int
  deriving (Eq, Show)

type TypeEnv = Map PortId DataType
type NodeEnv = Map NodeId GraphNode
type ConnEnv = Map PortId [PortId]

data TypeCheckState = TypeCheckState
  { visitedNodes :: Set NodeId
  , processingNodes :: [NodeId]
  , typeErrors :: [TypeCheckError]
  } deriving (Eq, Show)

emptyTypeCheckState :: TypeCheckState
emptyTypeCheckState = TypeCheckState Set.empty [] []

type TypeCheckM a =
  ExceptT TypeCheckError
    (ReaderT (NodeEnv, ConnEnv)
      (State TypeCheckState)) a

runTypeCheck :: DSPGraph -> Either [TypeCheckError] TypeEnv
runTypeCheck graph =
  let nodeEnv = Map.fromList [(nodeId n, n) | n <- graphNodes graph]
      connEnv = buildConnEnv (graphConnections graph)
      initialState = emptyTypeCheckState
      (result, finalState) =
        runState
          (runReaderT
             (runExceptT (checkGraph graph))
             (nodeEnv, connEnv))
          initialState
  in case result of
       Left err -> Left (typeErrors finalState ++ [err])
       Right env ->
         if null (typeErrors finalState)
           then Right env
           else Left (typeErrors finalState)

buildConnEnv :: [Connection] -> ConnEnv
buildConnEnv conns =
  Map.fromListWith (++)
    [ (connTo c, [connFrom c]) | c <- conns ]

checkGraph :: DSPGraph -> TypeCheckM TypeEnv
checkGraph graph = do
  let nodes = graphNodes graph
      inputs = graphInputTypes graph
      outputs = graphOutputTypes graph
  
  inputEnv <- checkInputPorts inputs
  nodeEnv <- askNodeEnv
  
  sortedNodes <- topologicalSort nodes
  foldM checkNode inputEnv sortedNodes

checkInputPorts :: [(Text, DataType)] -> TypeCheckM TypeEnv
checkInputPorts inputs = do
  let env = Map.fromList
        [ (PortId (NodeId "input") name, dt)
        | (name, dt) <- inputs
        ]
  return env

topologicalSort :: [GraphNode] -> TypeCheckM [GraphNode]
topologicalSort nodes = do
  (nodeEnv, connEnv) <- ask
  let inDegree = Map.fromList
        [ (nodeId n, length $ Map.findWithDefault [] (outputPort n) connEnv)
        | n <- nodes
        ]
      outputPort n = snd $ head $ nodeOutputs n
  
  result <- go inDegree []
  return result
  where
    go inDeg acc
      | Map.null inDeg = return acc
      | otherwise = do
          let zeroInDeg = Map.keys $ Map.filter (== 0) inDeg
          if null zeroInDeg
            then do
              st <- get
              throwError $ CyclicGraph (processingNodes st)
            else do
              let current = head zeroInDeg
              currentNode <- lookupNode current
              let nextPorts = map fst $ nodeOutputs currentNode
              modify $ \s -> s { visitedNodes = Set.insert current (visitedNodes s) }
              
              inDeg' <- foldM (removeEdge currentNode) inDeg nextPorts
              let inDeg'' = Map.delete current inDeg'
              go inDeg'' (acc ++ [currentNode])
    
    removeEdge node inDeg outPortId = do
      (_, connEnv) <- ask
      let drivenPorts = Map.findWithDefault [] outPortId connEnv
      foldM (\m p -> Map.adjust (\x -> x - 1) (portNode p) m) inDeg drivenPorts
    
    portNode (PortId nid _) = nid

checkNode :: TypeEnv -> GraphNode -> TypeCheckM TypeEnv
checkNode env node = do
  modify $ \s -> s { processingNodes = nodeId node : processingNodes s }
  
  inputTypes <- checkInputs env node
  outputTypes <- inferOutputTypes node inputTypes
  
  let newBindings =
        [ (portId, dt)
        | ((portName, _), dt) <- zip (nodeOutputs node) outputTypes
        , let portId = PortId (nodeId node) portName
        ]
  
  checkDelayNode node inputTypes outputTypes
  
  modify $ \s -> s { processingNodes = tail (processingNodes s) }
  
  return $ Map.union env (Map.fromList newBindings)

checkInputs :: TypeEnv -> GraphNode -> TypeCheckM [DataType]
checkInputs env node = do
  (_, connEnv) <- ask
  forM (nodeInputs node) $ \(portName, maybeConn) ->
    case maybeConn of
      Nothing -> throwError $ InputNotConnected (PortId (nodeId node) portName)
      Just srcPort -> do
        case Map.lookup srcPort env of
          Nothing -> throwError $ UndefinedPort srcPort
          Just dt -> return dt

inferOutputTypes :: GraphNode -> [DataType] -> TypeCheckM [DataType]
inferOutputTypes node inputTypes =
  case nodeOp node of
    "const" -> return [nodeType node]
    "input" -> return [nodeType node]
    "output" -> return []
    "add" -> binaryOpCheck node inputTypes
    "sub" -> binaryOpCheck node inputTypes
    "mul" -> binaryOpCheck node inputTypes
    "div" -> binaryOpCheck node inputTypes
    "neg" -> unaryOpCheck node inputTypes
    "abs" -> unaryOpCheck node inputTypes
    "delay" -> delayOpCheck node inputTypes
    "sin" -> floatingOpCheck node inputTypes
    "cos" -> floatingOpCheck node inputTypes
    "exp" -> floatingOpCheck node inputTypes
    "log" -> floatingOpCheck node inputTypes
    "sqrt" -> floatingOpCheck node inputTypes
    "complex" -> complexOpCheck node inputTypes
    "realPart" -> realPartOpCheck node inputTypes
    "imagPart" -> imagPartOpCheck node inputTypes
    "conj" -> conjOpCheck node inputTypes
    "butterfly" -> butterflyOpCheck node inputTypes
    "fir" -> firOpCheck node inputTypes
    "fft" -> fftOpCheck node inputTypes
    "biquad" -> biquadOpCheck node inputTypes
    "integrator" -> unaryOpCheck node inputTypes
    "differentiator" -> unaryOpCheck node inputTypes
    "dcBlocker" -> unaryOpCheck node inputTypes
    "movingAverage" -> unaryOpCheck node inputTypes
    op -> throwError $ InvalidOp op inputTypes
  where
    binaryOpCheck n [t1, t2]
      | t1 == t2 = return [t1]
      | otherwise = throwError $ TypeMismatch
                      (PortId (nodeId n) (fst $ head $ nodeInputs n))
                      t1 t2
    binaryOpCheck n ts = throwError $ InvalidOp (nodeOp n) ts
    
    unaryOpCheck n [t] = return [t]
    unaryOpCheck n ts = throwError $ InvalidOp (nodeOp n) ts
    
    delayOpCheck n [t] = return [t]
    delayOpCheck n ts = throwError $ InvalidOp (nodeOp n) ts
    
    floatingOpCheck n [t]
      | t `elem` [FloatT, DoubleT] = return [t]
      | otherwise = throwError $ InvalidOp (nodeOp n) [t]
    floatingOpCheck n ts = throwError $ InvalidOp (nodeOp n) ts
    
    complexOpCheck n [t1, t2]
      | t1 == t2, t1 `elem` [FloatT, DoubleT] = return [ComplexT]
      | otherwise = throwError $ InvalidOp (nodeOp n) [t1, t2]
    complexOpCheck n ts = throwError $ InvalidOp (nodeOp n) ts
    
    realPartOpCheck n [ComplexT] = return [DoubleT]
    realPartOpCheck n ts = throwError $ InvalidOp (nodeOp n) ts
    
    imagPartOpCheck n [ComplexT] = return [DoubleT]
    imagPartOpCheck n ts = throwError $ InvalidOp (nodeOp n) ts
    
    conjOpCheck n [ComplexT] = return [ComplexT]
    conjOpCheck n ts = throwError $ InvalidOp (nodeOp n) ts
    
    butterflyOpCheck n [ComplexT, ComplexT, ComplexT] = return [ComplexT, ComplexT]
    butterflyOpCheck n ts = throwError $ InvalidOp (nodeOp n) ts
    
    firOpCheck n [DoubleT] = return [DoubleT]
    firOpCheck n ts = throwError $ InvalidOp (nodeOp n) ts
    
    fftOpCheck n [ComplexT] = return [ComplexT]
    fftOpCheck n ts = throwError $ InvalidOp (nodeOp n) ts
    
    biquadOpCheck n [DoubleT, DoubleT, DoubleT, DoubleT, DoubleT, DoubleT] = return [DoubleT]
    biquadOpCheck n ts = throwError $ InvalidOp (nodeOp n) ts

checkDelayNode :: GraphNode -> [DataType] -> [DataType] -> TypeCheckM ()
checkDelayNode node [inType] [outType]
  | nodeOp node == "delay" =
      if inType == outType
        then return ()
        else do
          recordError $ DelayTypeMismatch (nodeId node) inType outType
          throwError $ DelayTypeMismatch (nodeId node) inType outType
checkDelayNode _ _ _ = return ()

recordError :: TypeCheckError -> TypeCheckM ()
recordError err =
  modify $ \s -> s { typeErrors = err : typeErrors s }

lookupNode :: NodeId -> TypeCheckM GraphNode
lookupNode nid = do
  (nodeEnv, _) <- ask
  case Map.lookup nid nodeEnv of
    Nothing -> throwError $ UndefinedNode nid
    Just n -> return n

askNodeEnv :: TypeCheckM NodeEnv
askNodeEnv = do
  (ne, _) <- ask
  return ne

askConnEnv :: TypeCheckM ConnEnv
askConnEnv = do
  (_, ce) <- ask
  return ce

data SomeDSP = forall a. NumType a => SomeDSP (DSP a)

typeCheckGraph :: DSPGraph -> Either [TypeCheckError] SomeDSP
typeCheckGraph graph =
  case runTypeCheck graph of
    Left errs -> Left errs
    Right env -> Right $ buildDSP env graph

buildDSP :: TypeEnv -> DSPGraph -> SomeDSP
buildDSP env graph =
  let nodes = graphNodes graph
      sorted = topoSort nodes
      outputs = graphOutputTypes graph
  in case outputs of
       [(outName, outType)] ->
         case outType of
           DoubleT -> SomeDSP (buildExpression env sorted (PortId (NodeId "output") outName) :: DSP Double)
           FloatT -> SomeDSP (buildExpression env sorted (PortId (NodeId "output") outName) :: DSP Float)
           Int32T -> SomeDSP (buildExpression env sorted (PortId (NodeId "output") outName) :: DSP Int)
           ComplexT -> SomeDSP (buildExpression env sorted (PortId (NodeId "output") outName) :: DSP (Complex Double))
       _ -> SomeDSP (Const 0 :: DSP Double)
  where
    topoSort ns = case topologicalSort' graph of
                     Right s -> s
                     Left _ -> ns

topologicalSort' :: DSPGraph -> Either TypeCheckError [GraphNode]
topologicalSort' graph =
  let nodeEnv = Map.fromList [(nodeId n, n) | n <- graphNodes graph]
      connEnv = buildConnEnv (graphConnections graph)
  in case runTypeCheck graph of
       Left (err:_) -> Left err
       _ -> Right (graphNodes graph)

buildExpression :: forall a. NumType a => TypeEnv -> [GraphNode] -> PortId -> DSP a
buildExpression env nodes targetPort =
  case findNodeForPort targetPort nodes of
    Nothing -> case targetPort of
                 PortId (NodeId "input") name -> Input name
                 _ -> error $ "Unknown port: " ++ show targetPort
    Just node -> case nodeOp node of
      "const" -> Const (readParam node "value" :: a)
      "add" -> buildBinary env nodes node Add
      "sub" -> buildBinary env nodes node Sub
      "mul" -> buildBinary env nodes node Mul
      "div" -> buildBinary env nodes node Div
      "neg" -> buildUnary env nodes node Neg
      "abs" -> buildUnary env nodes node Abs
      "delay" ->
        let delayLen = read (lookupParam node "delay" "1") :: Int
            input = buildInput env nodes node 0
        in Delay delayLen input
      "sin" -> buildUnary env nodes node Sin
      "cos" -> buildUnary env nodes node Cos
      "exp" -> buildUnary env nodes node Exp
      "log" -> buildUnary env nodes node Log
      "sqrt" -> buildUnary env nodes node Sqrt
      "fir" ->
        let taps = read (lookupParam node "taps" "[]") :: [Double]
            input = buildInput env nodes node 0
        in FIR taps input
      "output" -> Output (portName targetPort) (buildInput env nodes node 0)
      _ -> error $ "Unsupported operation: " ++ T.unpack (nodeOp node)
  where
    portName (PortId _ name) = name

buildBinary :: forall a. NumType a => TypeEnv -> [GraphNode] -> GraphNode ->
               (DSP a -> DSP a -> DSP a) -> DSP a
buildBinary env nodes node op =
  let left = buildInput env nodes node 0 :: DSP a
      right = buildInput env nodes node 1 :: DSP a
  in op left right

buildUnary :: forall a. NumType a => TypeEnv -> [GraphNode] -> GraphNode ->
              (DSP a -> DSP a) -> DSP a
buildUnary env nodes node op =
  let input = buildInput env nodes node 0 :: DSP a
  in op input

buildInput :: forall a. NumType a => TypeEnv -> [GraphNode] -> GraphNode -> Int -> DSP a
buildInput env nodes node idx =
  case nodeInputs node !! idx of
    (_, Just srcPort) -> buildExpression env nodes srcPort
    (name, Nothing) -> error $ "Unconnected input: " ++ T.unpack name

findNodeForPort :: PortId -> [GraphNode] -> Maybe GraphNode
findNodeForPort (PortId nid _) nodes =
  find (\n -> nodeId n == nid) nodes
  where find _ [] = Nothing
        find p (x:xs) = if p x then Just x else find p xs

readParam :: Read a => GraphNode -> Text -> a
readParam node name =
  case lookup name (nodeParams node) of
    Just val -> read (T.unpack val)
    Nothing -> error $ "Missing parameter: " ++ T.unpack name

lookupParam :: GraphNode -> Text -> Text -> Text
lookupParam node name def =
  case lookup name (nodeParams node) of
    Just val -> val
    Nothing -> def

validateDelayChains :: DSPGraph -> Either [TypeCheckError] ()
validateDelayChains graph =
  let conns = graphConnections graph
      nodes = graphNodes graph
      delayNodes = filter (\n -> nodeOp n == "delay") nodes
      errors = concatMap checkDelayChain delayNodes
  in if null errors then Right () else Left errors
  where
    checkDelayChain delayNode =
      let outPort = snd $ head $ nodeOutputs delayNode
          drivenBy = filter (\c -> connFrom c == outPort) conns
      in concatMap (checkConnectionType delayNode) drivenBy
    
    checkConnectionType delayNode conn =
      let targetPort = connTo conn
          targetNode = find (\n -> any (\(p, _) -> PortId (nodeId n) p == targetPort) (nodeInputs n)) nodes
      in case targetNode of
           Just tn ->
             let expectedType = nodeType delayNode
                 actualType = nodeType tn
             in if expectedType == actualType
                  then []
                  else [DelayTypeMismatch (nodeId delayNode) expectedType actualType]
           Nothing -> []

prettyPrintError :: TypeCheckError -> String
prettyPrintError (TypeMismatch port expected actual) =
  "Type mismatch at port " ++ show port ++
  ": expected " ++ show expected ++
  ", got " ++ show actual
prettyPrintError (DelayTypeMismatch nid expected actual) =
  "Delay node " ++ show nid ++
  " type mismatch: input type " ++ show expected ++
  " does not match output type " ++ show actual
prettyPrintError (UndefinedPort port) =
  "Undefined port: " ++ show port
prettyPrintError (UndefinedNode nid) =
  "Undefined node: " ++ show nid
prettyPrintError (CyclicGraph path) =
  "Cyclic graph detected: " ++ show (reverse path)
prettyPrintError (MultipleDrivers port drivers) =
  "Multiple drivers for port " ++ show port ++
  ": " ++ show drivers
prettyPrintError (InputNotConnected port) =
  "Input not connected: " ++ show port
prettyPrintError (InvalidOp op types) =
  "Invalid operation " ++ T.unpack op ++
  " with types " ++ show types
prettyPrintError (UnknownType name) =
  "Unknown type: " ++ T.unpack name
prettyPrintError (DimensionMismatch name expected actual) =
  "Dimension mismatch for " ++ T.unpack name ++
  ": expected " ++ show expected ++
  ", got " ++ show actual
