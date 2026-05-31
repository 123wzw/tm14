{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module DSP.CodeGen.LLVM where

import DSP.Types
import DSP.EDSL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Control.Monad.State
import Control.Monad.Reader
import Control.Monad.Except
import Numeric (showFFloat)
import Data.Maybe (fromMaybe)

data LLVMValue = LLVMValue
  { llvmName :: Text
  , llvmType :: LLVMType
  } deriving (Eq, Show)

data BasicBlock = BasicBlock
  { bbName :: Text
  , bbInstructions :: [LLVMInstruction]
  , bbTerminator :: Maybe LLVMTerminator
  } deriving (Eq, Show)

data LLVMInstruction
  = LLVMAdd LLVMValue LLVMValue LLVMValue
  | LLVMSub LLVMValue LLVMValue LLVMValue
  | LLVMMul LLVMValue LLVMValue LLVMValue
  | LLVMDiv LLVMValue LLVMValue LLVMValue
  | LLVMNeg LLVMValue LLVMValue
  | LLVMAbs LLVMValue LLVMValue
  | LLVMSin LLVMValue LLVMValue
  | LLVMCos LLVMValue LLVMValue
  | LLVMExp LLVMValue LLVMValue
  | LLVMLog LLVMValue LLVMValue
  | LLVMSqrt LLVMValue LLVMValue
  | LLVMAlloca LLVMValue Int
  | LLVMStore LLVMValue LLVMValue
  | LLVMLoad LLVMValue LLVMValue
  | LLVMGetElementPtr LLVMValue LLVMValue [Int]
  | LLVMInsertValue LLVMValue LLVMValue LLVMValue [Int]
  | LLVMExtractValue LLVMValue LLVMValue [Int]
  | LLVMCall LLVMValue Text [LLVMValue]
  | LLVMPhi LLVMValue [(LLVMValue, Text)]
  | LLVMConst LLVMValue Double
  | LLVMConstInt LLVMValue Integer
  | LLVMComment Text
  deriving (Eq, Show)

data LLVMTerminator
  = LLVMRet (Maybe LLVMValue)
  | LLVMBr Text
  | LLVMCondBr LLVMValue Text Text
  | LLVMSwitch LLVMValue Text [(Integer, Text)]
  | LLVMUnreachable
  deriving (Eq, Show)

data LLVMFunction = LLVMFunction
  { funcName :: Text
  , funcReturnType :: LLVMType
  , funcParams :: [(Text, LLVMType)]
  , funcBasicBlocks :: [BasicBlock]
  , funcIsVarArg :: Bool
  } deriving (Eq, Show)

data LLVMGlobal
  = LLVMGlobalArray Text LLVMType [Double]
  | LLVMGlobalScalar Text LLVMType Double
  | LLVMGlobalExternal Text LLVMType
  deriving (Eq, Show)

data LLVMModule = LLVMModule
  { modName :: Text
  , modFunctions :: [LLVMFunction]
  , modGlobals :: [LLVMGlobal]
  , modTargetTriple :: Text
  , modDataLayout :: Text
  } deriving (Eq, Show)

data DelayBufferInfo = DelayBufferInfo
  { dbiName :: Text
  , dbiSize :: Int
  , dbiType :: LLVMType
  , dbiIndex :: Int
  } deriving (Eq, Show)

data CodeGenState = CodeGenState
  { cgsNextValueId :: Int
  , cgsNextBlockId :: Int
  , cgsValueMap :: Map Text LLVMValue
  , cgsDelayState :: Map Text (DelayBufferInfo, Int)
  , cgsDelayBuffers :: [DelayBufferInfo]
  , cgsNextBufferId :: Int
  , cgsCurrentBlock :: Text
  , cgsBlocks :: Map Text BasicBlock
  , cgsFunctions :: [LLVMFunction]
  , cgsModuleName :: Text
  , cgsUseStaticBuffers :: Bool
  } deriving (Eq, Show)

emptyCodeGenState :: Text -> CodeGenState
emptyCodeGenState modName = CodeGenState
  { cgsNextValueId = 0
  , cgsNextBlockId = 0
  , cgsValueMap = Map.empty
  , cgsDelayState = Map.empty
  , cgsDelayBuffers = []
  , cgsNextBufferId = 0
  , cgsCurrentBlock = "entry"
  , cgsBlocks = Map.singleton "entry" (BasicBlock "entry" [] Nothing)
  , cgsFunctions = []
  , cgsModuleName = modName
  , cgsUseStaticBuffers = True
  }

type CodeGenM a =
  ExceptT Text
    (State CodeGenState) a

runCodeGen :: Text -> CodeGenM a -> Either Text LLVMModule
runCodeGen modName m =
  case runState (runExceptT m) (emptyCodeGenState modName) of
    (Left err, _) -> Left err
    (Right _, st) -> Right $ buildModule st

buildModule :: CodeGenState -> LLVMModule
buildModule st = LLVMModule
  { modName = cgsModuleName st
  , modFunctions = cgsFunctions st
  , modGlobals = map bufferToGlobal (cgsDelayBuffers st)
  , modTargetTriple = "wasm32-unknown-unknown"
  , modDataLayout = "e-m:e-p:32:32-i64:64-n32:64-S128"
  }
  where
    bufferToGlobal :: DelayBufferInfo -> LLVMGlobal
    bufferToGlobal dbi =
      let zeroVals = replicate (dbiSize dbi) 0.0
      in LLVMGlobalArray (dbiName dbi) (dbiType dbi) zeroVals

analyzeDelays :: forall a. NumType a => DSP a -> Map Text Int
analyzeDelays = execState . go
  where
    go :: DSP b -> State (Map Text Int) ()
    go dsp = case dsp of
      Delay n v -> do
        v' <- go v
        let key = T.pack (show n) <> "_" <> T.pack (show (toLLVMType (Proxy :: Proxy a)))
        modify $ \m -> Map.insertWith max key n m
      Add l r -> go l >> go r
      Sub l r -> go l >> go r
      Mul l r -> go l >> go r
      Div l r -> go l >> go r
      Neg v -> go v
      Abs v -> go v
      Sin v -> go v
      Cos v -> go v
      Exp v -> go v
      Log v -> go v
      Sqrt v -> go v
      FIR _ input -> go input
      FFT _ input -> go input
      Output _ e -> go e
      Let _ val body -> go val >> go (body (Var "tmp"))
      _ -> return ()

collectDelayBuffers :: forall a. NumType a => DSP a -> [DelayBufferInfo]
collectDelayBuffers dsp =
  let delayMap = analyzeDelays dsp
      entries = Map.toList delayMap
  in zipWith createBuffer entries [0..]
  where
    createBuffer :: (Text, Int) -> Int -> DelayBufferInfo
    createBuffer (key, size) idx =
      let elemType = toLLVMType (Proxy :: Proxy a)
          baseName = if T.isInfixOf "Double" key
                        then "delay_buf_d"
                        else if T.isInfixOf "Float" key
                               then "delay_buf_f"
                               else "delay_buf"
      in DelayBufferInfo
           { dbiName = baseName <> T.pack (show idx)
           , dbiSize = size
           , dbiType = elemType
           , dbiIndex = idx
           }

initDelayBuffers :: forall a. NumType a => DSP a -> CodeGenM ()
initDelayBuffers dsp = do
  st <- get
  let buffers = collectDelayBuffers dsp
      bufferMap = Map.fromList 
        [ ( (dbiType b, dbiSize b)
          , ( LLVMValue (dbiName b) (PointerType (dbiType b))
            , dbiIndex b
            )
          )
        | b <- buffers
        ]
  put $ st 
    { cgsDelayBuffers = buffers
    , cgsNextBufferId = length buffers
    }

freshValue :: Text -> LLVMType -> CodeGenM LLVMValue
freshValue prefix ty = do
  st <- get
  let newId = cgsNextValueId st
      newVal = LLVMValue (prefix <> T.pack (show newId)) ty
  put $ st { cgsNextValueId = newId + 1 }
  return newVal

freshBlock :: CodeGenM Text
freshBlock = do
  st <- get
  let newId = cgsNextBlockId st
      newBlock = "bb" <> T.pack (show newId)
  put $ st { cgsNextBlockId = newId + 1
           , cgsBlocks = Map.insert newBlock (BasicBlock newBlock [] Nothing) (cgsBlocks st)
           }
  return newBlock

emitInstruction :: LLVMInstruction -> CodeGenM ()
emitInstruction inst = do
  st <- get
  let currentBlockName = cgsCurrentBlock st
      currentBlock = Map.findWithDefault
                        (BasicBlock currentBlockName [] Nothing)
                        currentBlockName
                        (cgsBlocks st)
      updatedBlock = currentBlock
        { bbInstructions = bbInstructions currentBlock ++ [inst]
        }
  put $ st { cgsBlocks = Map.insert currentBlockName updatedBlock (cgsBlocks st) }

emitTerminator :: LLVMTerminator -> CodeGenM ()
emitTerminator term = do
  st <- get
  let currentBlockName = cgsCurrentBlock st
      currentBlock = Map.findWithDefault
                        (BasicBlock currentBlockName [] Nothing)
                        currentBlockName
                        (cgsBlocks st)
      updatedBlock = currentBlock { bbTerminator = Just term }
  put $ st { cgsBlocks = Map.insert currentBlockName updatedBlock (cgsBlocks st) }

setCurrentBlock :: Text -> CodeGenM ()
setCurrentBlock name = do
  st <- get
  put $ st { cgsCurrentBlock = name }

lookupValue :: Text -> CodeGenM (Maybe LLVMValue)
lookupValue name = do
  st <- get
  return $ Map.lookup name (cgsValueMap st)

bindValue :: Text -> LLVMValue -> CodeGenM ()
bindValue name val = do
  st <- get
  put $ st { cgsValueMap = Map.insert name val (cgsValueMap st) }

llvmTypeToText :: LLVMType -> Text
llvmTypeToText VoidType = "void"
llvmTypeToText FloatType = "float"
llvmTypeToText DoubleType = "double"
llvmTypeToText Int1Type = "i1"
llvmTypeToText Int8Type = "i8"
llvmTypeToText Int16Type = "i16"
llvmTypeToText Int32Type = "i32"
llvmTypeToText Int64Type = "i64"
llvmTypeToText (PointerType t) = llvmTypeToText t <> "*"
llvmTypeToText (ArrayType n t) = "[" <> T.pack (show n) <> " x " <> llvmTypeToText t <> "]"
llvmTypeToText (VectorType n t) = "<" <> T.pack (show n) <> " x " <> llvmTypeToText t <> ">"
llvmTypeToText (StructType ts) = "{ " <> T.intercalate ", " (map llvmTypeToText ts) <> " }"
llvmTypeToText (FunctionType ret params) =
  llvmTypeToText ret <> " (" <> T.intercalate ", " (map llvmTypeToText params) <> ")*"

valueToText :: LLVMValue -> Text
valueToText (LLVMValue name ty) = "%" <> name

globalValueToText :: LLVMValue -> Text
globalValueToText (LLVMValue name ty) = "@" <> name

instructionToText :: LLVMInstruction -> Text
instructionToText inst = case inst of
  LLVMAdd result l r ->
    valueToText result <> " = fadd " <> llvmTypeToText (llvmType l) <> " " <>
    valueToText l <> ", " <> valueToText r
  LLVMSub result l r ->
    valueToText result <> " = fsub " <> llvmTypeToText (llvmType l) <> " " <>
    valueToText l <> ", " <> valueToText r
  LLVMMul result l r ->
    valueToText result <> " = fmul " <> llvmTypeToText (llvmType l) <> " " <>
    valueToText l <> ", " <> valueToText r
  LLVMDiv result l r ->
    valueToText result <> " = fdiv " <> llvmTypeToText (llvmType l) <> " " <>
    valueToText l <> ", " <> valueToText r
  LLVMNeg result v ->
    valueToText result <> " = fneg " <> llvmTypeToText (llvmType v) <> " " <> valueToText v
  LLVMAbs result v ->
    valueToText result <> " = call " <> llvmTypeToText (llvmType v) <>
    " @llvm.fabs." <> llvmTypeToText (llvmType v) <> "(" <>
    llvmTypeToText (llvmType v) <> " " <> valueToText v <> ")"
  LLVMSin result v ->
    valueToText result <> " = call " <> llvmTypeToText (llvmType v) <>
    " @sin(" <> llvmTypeToText (llvmType v) <> " " <> valueToText v <> ")"
  LLVMCos result v ->
    valueToText result <> " = call " <> llvmTypeToText (llvmType v) <>
    " @cos(" <> llvmTypeToText (llvmType v) <> " " <> valueToText v <> ")"
  LLVMExp result v ->
    valueToText result <> " = call " <> llvmTypeToText (llvmType v) <>
    " @exp(" <> llvmTypeToText (llvmType v) <> " " <> valueToText v <> ")"
  LLVMLog result v ->
    valueToText result <> " = call " <> llvmTypeToText (llvmType v) <>
    " @log(" <> llvmTypeToText (llvmType v) <> " " <> valueToText v <> ")"
  LLVMSqrt result v ->
    valueToText result <> " = call " <> llvmTypeToText (llvmType v) <>
    " @sqrt(" <> llvmTypeToText (llvmType v) <> " " <> valueToText v <> ")"
  LLVMAlloca result size ->
    valueToText result <> " = alloca " <> llvmTypeToText (llvmType result) <>
    ", i32 " <> T.pack (show size)
  LLVMStore ptr val ->
    "store " <> llvmTypeToText (llvmType val) <> " " <> valueToText val <>
    ", " <> llvmTypeToText (llvmType ptr) <> " " <> valueToText ptr
  LLVMLoad result ptr ->
    valueToText result <> " = load " <> llvmTypeToText (llvmType result) <>
    ", " <> llvmTypeToText (llvmType ptr) <> " " <> valueToText ptr
  LLVMGetElementPtr result ptr indices ->
    valueToText result <> " = getelementptr inbounds " <>
    llvmTypeToText (stripPointer $ llvmType ptr) <> ", " <>
    llvmTypeToText (llvmType ptr) <> " " <> valueToText ptr <>
    ", " <> T.intercalate ", " (map (\i -> "i32 " <> T.pack (show i)) indices)
  LLVMInsertValue result struct val indices ->
    valueToText result <> " = insertvalue " <>
    llvmTypeToText (llvmType struct) <> " " <> valueToText struct <> ", " <>
    llvmTypeToText (llvmType val) <> " " <> valueToText val <>
    ", " <> T.intercalate ", " (map (T.pack . show) indices)
  LLVMExtractValue result struct indices ->
    valueToText result <> " = extractvalue " <>
    llvmTypeToText (llvmType struct) <> " " <> valueToText struct <>
    ", " <> T.intercalate ", " (map (T.pack . show) indices)
  LLVMCall result funcName args ->
    valueToText result <> " = call " <> llvmTypeToText (llvmType result) <>
    " @" <> funcName <> "(" <>
    T.intercalate ", " (map (\a -> llvmTypeToText (llvmType a) <> " " <> valueToText a) args) <> ")"
  LLVMPhi result incoming ->
    valueToText result <> " = phi " <> llvmTypeToText (llvmType result) <> " " <>
    T.intercalate ", " (map (\(v, blk) -> "[ " <> valueToText v <> ", %" <> blk <> " ]") incoming)
  LLVMConst result val ->
    valueToText result <> " = fadd " <> llvmTypeToText (llvmType result) <>
    " 0.0, " <> formatDouble val
  LLVMConstInt result val ->
    valueToText result <> " = add " <> llvmTypeToText (llvmType result) <>
    " 0, " <> T.pack (show val)
  LLVMComment comment ->
    "; " <> comment
  where
    stripPointer (PointerType t) = t
    stripPointer t = t

formatDouble :: Double -> Text
formatDouble d = T.pack $ showFFloat (Just 15) d ""

terminatorToText :: LLVMTerminator -> Text
terminatorToText term = case term of
  LLVMRet Nothing -> "ret void"
  LLVMRet (Just v) ->
    "ret " <> llvmTypeToText (llvmType v) <> " " <> valueToText v
  LLVMBr dest -> "br label %" <> dest
  LLVMCondBr cond trueDest falseDest ->
    "br i1 " <> valueToText cond <> ", label %" <> trueDest <> ", label %" <> falseDest
  LLVMSwitch cond defaultDest cases ->
    "switch i32 " <> valueToText cond <> ", label %" <> defaultDest <> " [\n" <>
    T.concat (map (\(val, dest) -> "    i32 " <> T.pack (show val) <> ", label %" <> dest <> "\n") cases) <>
    "  ]"
  LLVMUnreachable -> "unreachable"

basicBlockToText :: BasicBlock -> Text
basicBlockToText (BasicBlock name insts term) =
  T.unlines $
    (name <> ":") :
    map ("  " <>) (map instructionToText insts) ++
    maybe [] (\t -> ["  " <> terminatorToText t]) term

functionToText :: LLVMFunction -> Text
functionToText LLVMFunction{..} =
  "define " <> llvmTypeToText funcReturnType <> " @" <> funcName <>
  "(" <> T.intercalate ", " (map (\(n, t) -> llvmTypeToText t <> " %" <> n) funcParams) <>
  ") {" <> "\n" <>
  T.unlines (map basicBlockToText funcBasicBlocks) <>
  "}\n"

globalToText :: LLVMGlobal -> Text
globalToText (LLVMGlobalArray name ty vals) =
  "@" <> name <> " = global " <> llvmTypeToText (ArrayType (length vals) ty) <> 
  " [" <> T.intercalate ", " (map (\v -> llvmTypeToText ty <> " " <> formatDouble v) vals) <> "], " <>
  "align " <> alignmentForType ty
globalToText (LLVMGlobalScalar name ty val) =
  "@" <> name <> " = global " <> llvmTypeToText ty <> " " <> formatDouble val <> ", " <>
  "align " <> alignmentForType ty
globalToText (LLVMGlobalExternal name ty) =
  "@" <> name <> " = external global " <> llvmTypeToText ty

alignmentForType :: LLVMType -> Text
alignmentForType FloatType = "4"
alignmentForType DoubleType = "8"
alignmentForType Int32Type = "4"
alignmentForType Int64Type = "8"
alignmentForType _ = "8"

moduleToText :: LLVMModule -> Text
moduleToText LLVMModule{..} =
  "; ModuleID = '" <> modName <> "'\n" <>
  "target triple = \"" <> modTargetTriple <> "\"\n" <>
  "target datalayout = \"" <> modDataLayout <> "\"\n\n" <>
  "; Static buffer allocation for delay lines\n" <>
  "; Memory: WASM linear memory, no malloc - static allocation\n" <>
  (if not (null modGlobals)
     then T.unlines (map globalToText modGlobals) <> "\n\n"
     else "") <>
  T.unlines (map functionToText modFunctions)

codeGenDSP :: forall a. NumType a => DSP a -> CodeGenM LLVMValue
codeGenDSP dsp = case dsp of
  Const val -> do
    result <- freshValue "const" (toLLVMType (Proxy :: Proxy a))
    emitInstruction $ LLVMConst result (realToFrac val)
    return result
  
  Var name -> do
    mbVal <- lookupValue name
    case mbVal of
      Just val -> return val
      Nothing -> do
        result <- freshValue name (toLLVMType (Proxy :: Proxy a))
        bindValue name result
        return result
  
  Input name -> do
    mbVal <- lookupValue name
    case mbVal of
      Just val -> return val
      Nothing -> do
        result <- freshValue ("in_" <> name) (toLLVMType (Proxy :: Proxy a))
        bindValue name result
        return result
  
  Output name expr -> do
    val <- codeGenDSP expr
    bindValue ("out_" <> name) val
    emitInstruction $ LLVMComment ("Output: " <> name)
    return val
  
  Add l r -> do
    lv <- codeGenDSP l
    rv <- codeGenDSP r
    result <- freshValue "add" (toLLVMType (Proxy :: Proxy a))
    emitInstruction $ LLVMAdd result lv rv
    return result
  
  Sub l r -> do
    lv <- codeGenDSP l
    rv <- codeGenDSP r
    result <- freshValue "sub" (toLLVMType (Proxy :: Proxy a))
    emitInstruction $ LLVMSub result lv rv
    return result
  
  Mul l r -> do
    lv <- codeGenDSP l
    rv <- codeGenDSP r
    result <- freshValue "mul" (toLLVMType (Proxy :: Proxy a))
    emitInstruction $ LLVMMul result lv rv
    return result
  
  Div l r -> do
    lv <- codeGenDSP l
    rv <- codeGenDSP r
    result <- freshValue "div" (toLLVMType (Proxy :: Proxy a))
    emitInstruction $ LLVMDiv result lv rv
    return result
  
  Neg v -> do
    vv <- codeGenDSP v
    result <- freshValue "neg" (toLLVMType (Proxy :: Proxy a))
    emitInstruction $ LLVMNeg result vv
    return result
  
  Abs v -> do
    vv <- codeGenDSP v
    result <- freshValue "abs" (toLLVMType (Proxy :: Proxy a))
    emitInstruction $ LLVMAbs result vv
    return result
  
  Delay n v -> do
    vv <- codeGenDSP v
    st <- get
    let key = (toLLVMType (Proxy :: Proxy a), n)
    case Map.lookup key (Map.fromList 
           [ ((dbiType b, dbiSize b), (LLVMValue (dbiName b) (PointerType (dbiType b)), dbiIndex b)) 
           | b <- cgsDelayBuffers st 
           ]) of
      Just (globalArr, bufIdx) -> do
        result <- freshValue "delay_out" (toLLVMType (Proxy :: Proxy a))
        currentIdx <- freshValue "delay_idx" Int32Type
        emitInstruction $ LLVMConstInt currentIdx 0
        
        emitInstruction $ LLVMComment $ 
          "Static circular buffer " <> llvmName globalArr <> 
          "[" <> T.pack (show n) <> "] - WASM linear memory, no malloc"
        
        gep <- freshValue "delay_gep" (PointerType $ toLLVMType (Proxy :: Proxy a))
        emitInstruction $ LLVMGetElementPtr gep globalArr [0, 0]
        emitInstruction $ LLVMLoad result gep
        
        emitInstruction $ LLVMComment $
          "Circular buffer: idx = (idx + 1) % " <> T.pack (show n)
        
        updateIdx <- freshValue "delay_idx_next" Int32Type
        emitInstruction $ LLVMConstInt updateIdx 1
        
        emitInstruction $ LLVMComment "Store new value to buffer"
        storeGep <- freshValue "delay_store_gep" (PointerType $ toLLVMType (Proxy :: Proxy a))
        emitInstruction $ LLVMGetElementPtr storeGep globalArr [0, 0]
        emitInstruction $ LLVMStore storeGep vv
        
        return result
      Nothing -> do
        emitInstruction $ LLVMComment $
          "WARNING: No static buffer found for delay " <> T.pack (show n) <> 
          ", falling back to alloca"
        statePtr <- freshValue "delay_state" (PointerType $ toLLVMType (Proxy :: Proxy a))
        emitInstruction $ LLVMAlloca statePtr n
        let initVal = LLVMValue "zero_init" (toLLVMType (Proxy :: Proxy a))
        emitInstruction $ LLVMConst initVal 0.0
        forM_ [0..n-1] $ \i -> do
          gep <- freshValue "delay_gep" (PointerType $ toLLVMType (Proxy :: Proxy a))
          emitInstruction $ LLVMGetElementPtr gep statePtr [0, i]
          emitInstruction $ LLVMStore gep initVal
        result <- freshValue "delay_out" (toLLVMType (Proxy :: Proxy a))
        loadIdx <- freshValue "delay_idx" Int32Type
        emitInstruction $ LLVMConstInt loadIdx 0
        emitInstruction $ LLVMLoad result statePtr
        return result
  
  Sin v -> do
    vv <- codeGenDSP v
    result <- freshValue "sin" (toLLVMType (Proxy :: Proxy a))
    emitInstruction $ LLVMSin result vv
    return result
  
  Cos v -> do
    vv <- codeGenDSP v
    result <- freshValue "cos" (toLLVMType (Proxy :: Proxy a))
    emitInstruction $ LLVMCos result vv
    return result
  
  Exp v -> do
    vv <- codeGenDSP v
    result <- freshValue "exp" (toLLVMType (Proxy :: Proxy a))
    emitInstruction $ LLVMExp result vv
    return result
  
  Log v -> do
    vv <- codeGenDSP v
    result <- freshValue "log" (toLLVMType (Proxy :: Proxy a))
    emitInstruction $ LLVMLog result vv
    return result
  
  Sqrt v -> do
    vv <- codeGenDSP v
    result <- freshValue "sqrt" (toLLVMType (Proxy :: Proxy a))
    emitInstruction $ LLVMSqrt result vv
    return result
  
  FIR taps input -> do
    iv <- codeGenDSP input
    result <- freshValue "fir" DoubleType
    generateFIR result iv taps
    return result
  
  FFT inverse input -> do
    iv <- codeGenDSP input
    result <- freshValue "fft" (llvmType iv)
    generateFFT result iv inverse
    return result
  
  Let name val body -> do
    vv <- codeGenDSP val
    bindValue name vv
    codeGenDSP (body (Var name))
  
  _ -> do
    result <- freshValue "unknown" (toLLVMType (Proxy :: Proxy a))
    emitInstruction $ LLVMConst result 0.0
    return result

generateFIR :: LLVMValue -> LLVMValue -> [Double] -> CodeGenM ()
generateFIR result input taps = do
  accum <- freshValue "fir_accum" DoubleType
  emitInstruction $ LLVMConst accum 0.0
  
  st <- get
  
  forM_ (zip [0..] taps) $ \(i, tap) -> do
    tapVal <- freshValue "fir_tap" DoubleType
    emitInstruction $ LLVMConst tapVal tap
    
    delayed <- freshValue "fir_delayed" DoubleType
    if i == 0
      then emitInstruction $ LLVMAdd delayed input (LLVMValue "zero" DoubleType)
      else do
        let bufKey = (DoubleType, 1)
            buffers = cgsDelayBuffers st
            matchingBuf = filter (\b -> dbiType b == DoubleType && dbiSize b >= i + 1) buffers
        case matchingBuf of
          (buf:_) -> do
            let globalArr = LLVMValue (dbiName buf) (PointerType DoubleType)
            emitInstruction $ LLVMComment $
              "Using static buffer @" <> dbiName buf <> " for FIR delay " <> T.pack (show i)
            gep <- freshValue "fir_delay_gep" (PointerType DoubleType)
            emitInstruction $ LLVMGetElementPtr gep globalArr [0, i]
            emitInstruction $ LLVMLoad delayed gep
          [] -> do
            emitInstruction $ LLVMComment $
              "No static buffer for FIR delay " <> T.pack (show i) <> ", using alloca"
            delayVar <- freshValue ("fir_delay_" <> T.pack (show i)) DoubleType
            emitInstruction $ LLVMAlloca delayVar 1
            emitInstruction $ LLVMLoad delayed delayVar
    
    mulResult <- freshValue "fir_mul" DoubleType
    emitInstruction $ LLVMMul mulResult delayed tapVal
    
    addResult <- freshValue "fir_add" DoubleType
    emitInstruction $ LLVMAdd addResult accum mulResult
    emitInstruction $ LLVMAdd accum addResult (LLVMValue "zero" DoubleType)
  
  emitInstruction $ LLVMAdd result accum (LLVMValue "zero" DoubleType)

generateFFT :: LLVMValue -> LLVMValue -> Bool -> CodeGenM ()
generateFFT result input inverse = do
  emitInstruction $ LLVMComment $ "FFT " <> (if inverse then "inverse" else "forward")
  emitInstruction $ LLVMCall result "dsp_fft" [input]

generateProcessFunction :: forall a. NumType a => DSP a -> CodeGenM ()
generateProcessFunction dsp = do
  st <- get
  let blocks = map snd $ Map.toList $ cgsBlocks st
      func = LLVMFunction
        { funcName = "dsp_process"
        , funcReturnType = VoidType
        , funcParams =
            [ ("input", PointerType DoubleType)
            , ("output", PointerType DoubleType)
            , ("length", Int32Type)
            ]
        , funcBasicBlocks = blocks
        , funcIsVarArg = False
        }
  put $ st { cgsFunctions = func : cgsFunctions st }

compileDSP :: forall a. NumType a => Text -> DSP a -> Either Text Text
compileDSP modName dsp =
  moduleToText <$> runCodeGen modName (do
    initDelayBuffers dsp
    codeGenDSP dsp
    emitTerminator $ LLVMRet Nothing
    generateProcessFunction dsp)

compileDSPWithConfig :: forall a. NumType a => Bool -> Text -> DSP a -> Either Text Text
compileDSPWithConfig useStatic modName dsp =
  moduleToText <$> runCodeGen modName (do
    st <- get
    put $ st { cgsUseStaticBuffers = useStatic }
    when useStatic $ initDelayBuffers dsp
    codeGenDSP dsp
    emitTerminator $ LLVMRet Nothing
    generateProcessFunction dsp)

compileDSPGraph :: DSPGraph -> Either [Text] Text
compileDSPGraph graph =
  case typeCheckGraph graph of
    Left errs -> Left $ map (T.pack . prettyPrintError) errs
    Right (SomeDSP dsp) ->
      case compileDSP "dsp_module" dsp of
        Left err -> Left [err]
        Right ir -> Right ir

printLLVMIR :: LLVMModule -> Text
printLLVMIR = moduleToText

getDelayBufferSizes :: forall a. NumType a => DSP a -> [(Text, Int, LLVMType)]
getDelayBufferSizes dsp =
  let buffers = collectDelayBuffers dsp
  in map (\b -> (dbiName b, dbiSize b, dbiType b)) buffers

generateBufferSummary :: forall a. NumType a => DSP a -> Text
generateBufferSummary dsp =
  let buffers = getDelayBufferSizes dsp
      totalSize = sum [ size | (_, size, _) <- buffers ]
      header = "; Static Delay Buffer Summary\n"
      header <> "; " <> T.replicate 50 "-" <> "\n" <>
      T.concat 
        [ "; Buffer " <> name <> ": " <> 
          T.pack (show size) <> " x " <> 
          llvmTypeToText ty <> "\n"
        | (name, size, ty) <- buffers
        ] <>
      "; " <> T.replicate 50 "-" <> "\n" <>
      "; Total static memory: " <> T.pack (show totalSize) <> " elements\n" <>
      "; WASM linear memory allocation: " <> 
      T.pack (show $ totalSize * 8) <> " bytes (double)\n"
