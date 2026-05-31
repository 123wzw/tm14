module Update exposing (..)

import Model exposing (..)
import Dict exposing (Dict)
import List
import Maybe
import Json.Decode as D
import Json.Encode as E

port compileAndRun : E.Value -> Cmd msg
port exportGraph : E.Value -> Cmd msg
port importGraph : () -> Cmd msg
port graphImported : (E.Value -> msg) -> Sub msg
port compilationResult : (D.Value -> msg) -> Sub msg
port executionResult : (D.Value -> msg) -> Sub msg
port llvmStatus : (D.Value -> msg) -> Sub msg

type Msg
    = NoOp
    | MouseMove (Float, Float)
    | MouseUp
    | NodeMouseDown NodeId (Float, Float)
    | PortMouseDown PortId (Float, Float)
    | PortMouseUp PortId
    | PaletteDragStart String (Float, Float)
    | DeleteNode NodeId
    | SelectNode (Maybe NodeId)
    | UpdateParam NodeId String String
    | AddNode String (Float, Float)
    | CreateConnection PortId PortId
    | RemoveConnection Connection
    | ClearCanvas
    | Compile
    | CompilationResult D.Value
    | ExecutionResult D.Value
    | LLVMStatus D.Value
    | ExportGraph
    | ImportGraph
    | GraphImported E.Value
    | LoadExample String
    | SetConsoleTab ConsoleTab
    | ZoomIn
    | ZoomOut
    | ResetZoom

update : Msg -> Model -> (Model, Cmd Msg)
update msg model =
    case msg of
        NoOp ->
            (model, Cmd.none)

        MouseMove (x, y) ->
            let
                newModel = { model | mousePosition = (x, y) }
            in
            case model.dragState of
                DraggingNode nodeId (offsetX, offsetY) ->
                    let
                        (canvasX, canvasY) = model.canvasOffset
                        rawPos = ((x - canvasX - offsetX) / model.zoom, (y - canvasY - offsetY) / model.zoom)
                        newPos = snapToGrid rawPos 20
                        updatedGraph = updateNodePosition model.graph nodeId newPos
                    in
                    ( { newModel | graph = updatedGraph }, Cmd.none )

                DraggingConnection _ _ ->
                    ( newModel, Cmd.none )

                DraggingPalette op (startX, startY) ->
                    ( newModel, Cmd.none )

                _ ->
                    ( newModel, Cmd.none )

        MouseUp ->
            case model.dragState of
                DraggingPalette op (startX, startY) ->
                    let
                        (canvasX, canvasY) = model.canvasOffset
                        dropPos = ((model.mousePosition |> Tuple.first - canvasX) / model.zoom, (model.mousePosition |> Tuple.second - canvasY) / model.zoom)
                        (newModel, _) = update (AddNode op dropPos) { model | dragState = NoDrag }
                    in
                    ( newModel, Cmd.none )

                _ ->
                    ( { model | dragState = NoDrag }, Cmd.none )

        NodeMouseDown nodeId (offsetX, offsetY) ->
            ( { model
                | dragState = DraggingNode nodeId (offsetX, offsetY)
                , selectedNode = Just nodeId
              }
            , Cmd.none
            )

        PortMouseDown portId (x, y) ->
            ( { model | dragState = DraggingConnection portId (x, y) }
            , Cmd.none
            )

        PortMouseUp portId ->
            case model.dragState of
                DraggingConnection fromPort _ ->
                    if canConnect model.graph fromPort portId then
                        update (CreateConnection fromPort portId) model
                    else
                        ( { model | dragState = NoDrag }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        PaletteDragStart op (x, y) ->
            ( { model | dragState = DraggingPalette op (x, y) }
            , Cmd.none
            )

        DeleteNode nodeId ->
            let
                updatedGraph = deleteNode model.graph nodeId
                newSelected =
                    if model.selectedNode == Just nodeId then
                        Nothing
                    else
                        model.selectedNode
            in
            ( { model
                | graph = updatedGraph
                , selectedNode = newSelected
              }
            , Cmd.none
            )

        SelectNode nodeId ->
            ( { model | selectedNode = nodeId }, Cmd.none )

        UpdateParam nodeId paramName value ->
            let
                updatedGraph = updateNodeParam model.graph nodeId paramName value
            in
            ( { model | graph = updatedGraph }, Cmd.none )

        AddNode op (x, y) ->
            case findNodeType model.nodeTypes op of
                Just nodeType ->
                    let
                        newId = "node_" ++ String.fromInt model.nextNodeId
                        snappedPos = snapToGrid (x, y) 20
                        node = createNode newId nodeType snappedPos
                        updatedNodes = Dict.insert newId node model.graph.nodes
                        updatedInputTypes =
                            if op == "input" then
                                let
                                    name = Maybe.withDefault "in" (Dict.get "name" node.params)
                                in
                                Dict.insert name node.nodeType model.graph.inputTypes
                            else
                                model.graph.inputTypes
                        updatedOutputTypes =
                            if op == "output" then
                                let
                                    name = Maybe.withDefault "out" (Dict.get "name" node.params)
                                in
                                Dict.insert name node.nodeType model.graph.outputTypes
                            else
                                model.graph.outputTypes
                        updatedGraph =
                            { model.graph
                                | nodes = updatedNodes
                                , inputTypes = updatedInputTypes
                                , outputTypes = updatedOutputTypes
                            }
                    in
                    ( { model
                        | graph = updatedGraph
                        , nextNodeId = model.nextNodeId + 1
                        , selectedNode = Just newId
                      }
                    , Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none )

        CreateConnection fromPort toPort ->
            let
                updatedGraph = addConnection model.graph fromPort toPort
            in
            ( { model
                | graph = updatedGraph
                , dragState = NoDrag
              }
            , Cmd.none
            )

        RemoveConnection conn ->
            let
                updatedGraph = removeConnection model.graph conn
            in
            ( { model | graph = updatedGraph }, Cmd.none )

        ClearCanvas ->
            ( { model
                | graph =
                    { nodes = Dict.empty
                    , connections = []
                    , inputTypes = Dict.empty
                    , outputTypes = Dict.empty
                    }
                , selectedNode = Nothing
                , consoleErrors = []
                , llvmIR = ""
                , executionOutput = ""
              }
            , Cmd.none
            )

        Compile ->
            ( model, compileAndRun (compileRequest model.graph) )

        CompilationResult value ->
            let
                decoded = D.decodeValue compilationResultDecoder value
            in
            case decoded of
                Ok result ->
                    if result.success then
                        ( { model
                            | llvmIR = Maybe.withDefault "" result.llvmIR
                            , consoleTab = ConsoleIR
                            , consoleErrors = []
                            , consoleContent = Maybe.withDefault "" result.llvmIR
                          }
                        , Cmd.none
                        )
                    else
                        ( { model
                            | consoleErrors = [ Maybe.withDefault "Unknown error" result.error ]
                            , consoleTab = ConsoleErrors
                            , consoleContent = Maybe.withDefault "Unknown error" result.error
                          }
                        , Cmd.none
                        )

                Err err ->
                    ( { model
                        | consoleErrors = [ "Parse error: " ++ err ]
                        , consoleTab = ConsoleErrors
                      }
                    , Cmd.none
                    )

        ExecutionResult value ->
            let
                decoded = D.decodeValue executionResultDecoder value
            in
            case decoded of
                Ok result ->
                    if result.success then
                        ( { model
                            | executionOutput = result.output
                            , consoleTab = ConsoleOutput
                            , consoleContent = result.output
                          }
                        , Cmd.none
                        )
                    else
                        ( { model
                            | consoleErrors = [ Maybe.withDefault "Execution error" result.error ]
                            , consoleTab = ConsoleErrors
                          }
                        , Cmd.none
                        )

                Err err ->
                    ( { model
                        | consoleErrors = [ "Execution parse error: " ++ err ]
                        , consoleTab = ConsoleErrors
                      }
                    , Cmd.none
                    )

        LLVMStatus value ->
            let
                decoded = D.decodeValue llvmStatusDecoder value
            in
            case decoded of
                Ok status ->
                    case status.status of
                        "ready" ->
                            ( { model | llvmStatus = LLVMReady }, Cmd.none )
                        "warning" ->
                            ( { model | llvmStatus = LLVMWarning (Maybe.withDefault "" status.message) }, Cmd.none )
                        "error" ->
                            ( { model | llvmStatus = LLVMError (Maybe.withDefault "" status.message) }, Cmd.none )
                        _ ->
                            ( model, Cmd.none )

                Err _ ->
                    ( model, Cmd.none )

        ExportGraph ->
            ( model, exportGraph (encodeDSPGraph model.graph) )

        ImportGraph ->
            ( model, importGraph () )

        GraphImported value ->
            let
                decoded = D.decodeValue decodeDSPGraph value
            in
            case decoded of
                Ok graph ->
                    ( { model
                        | graph = graph
                        , nextNodeId = findMaxNodeId graph.nodes + 1
                      }
                    , Cmd.none
                    )

                Err err ->
                    ( { model
                        | consoleErrors = [ "Import error: " ++ err ]
                        , consoleTab = ConsoleErrors
                      }
                    , Cmd.none
                    )

        LoadExample name ->
            case loadExample name of
                Just graph ->
                    ( { model
                        | graph = graph
                        , nextNodeId = findMaxNodeId graph.nodes + 1
                      }
                    , Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none )

        SetConsoleTab tab ->
            let
                content =
                    case tab of
                        ConsoleErrors -> String.join "\n" model.consoleErrors
                        ConsoleIR -> model.llvmIR
                        ConsoleOutput -> model.executionOutput
            in
            ( { model
                | consoleTab = tab
                , consoleContent = content
              }
            , Cmd.none
            )

        ZoomIn ->
            ( { model | zoom = min 3.0 (model.zoom * 1.2) }, Cmd.none )

        ZoomOut ->
            ( { model | zoom = max 0.3 (model.zoom / 1.2) }, Cmd.none )

        ResetZoom ->
            ( { model | zoom = 1.0 }, Cmd.none )

updateNodePosition : DSPGraph -> NodeId -> (Float, Float) -> DSPGraph
updateNodePosition graph nodeId pos =
    let
        updateFunc node =
            if node.id == nodeId then
                { node | position = pos }
            else
                node
        updatedNodes = Dict.map (\_ -> updateFunc) graph.nodes
    in
    { graph | nodes = updatedNodes }

updateNodeParam : DSPGraph -> NodeId -> String -> String -> DSPGraph
updateNodeParam graph nodeId paramName value =
    let
        updateFunc node =
            if node.id == nodeId then
                { node | params = Dict.insert paramName value node.params }
            else
                node
        updatedNodes = Dict.map (\_ -> updateFunc) graph.nodes
    in
    { graph | nodes = updatedNodes }

deleteNode : DSPGraph -> NodeId -> DSPGraph
deleteNode graph nodeId =
    let
        isNotInvolvingNode conn =
            conn.from.nodeId /= nodeId && conn.to.nodeId /= nodeId
        updatedConnections = List.filter isNotInvolvingNode graph.connections
        updatedNodes = Dict.remove nodeId graph.nodes
        node = Dict.get nodeId graph.nodes
        updatedInputTypes =
            case node of
                Just n ->
                    if n.op == "input" then
                        let
                            name = Maybe.withDefault "in" (Dict.get "name" n.params)
                        in
                        Dict.remove name graph.inputTypes
                    else
                        graph.inputTypes
                Nothing ->
                    graph.inputTypes
        updatedOutputTypes =
            case node of
                Just n ->
                    if n.op == "output" then
                        let
                            name = Maybe.withDefault "out" (Dict.get "name" n.params)
                        in
                        Dict.remove name graph.outputTypes
                    else
                        graph.outputTypes
                Nothing ->
                    graph.outputTypes
    in
    { graph
        | nodes = updatedNodes
        , connections = updatedConnections
        , inputTypes = updatedInputTypes
        , outputTypes = updatedOutputTypes
    }

addConnection : DSPGraph -> PortId -> PortId -> DSPGraph
addConnection graph fromPort toPort =
    let
        newConn = { from = fromPort, to = toPort }
        removeExisting conn =
            not (conn.to == toPort)
        updatedConnections = newConn :: List.filter removeExisting graph.connections
        updateInputPort node =
            if node.id == toPort.nodeId then
                let
                    updatePort port =
                        if port.id.portName == toPort.portName then
                            { port | connectedTo = Just fromPort }
                        else
                            port
                    updatedInputs = Dict.map (\_ -> updatePort) node.inputs
                in
                { node | inputs = updatedInputs }
            else
                node
        updatedNodes = Dict.map (\_ -> updateInputPort) graph.nodes
    in
    { graph
        | connections = updatedConnections
        , nodes = updatedNodes
    }

removeConnection : DSPGraph -> Connection -> DSPGraph
removeConnection graph conn =
    let
        updatedConnections = List.filter (\c -> c /= conn) graph.connections
        updateInputPort node =
            if node.id == conn.to.nodeId then
                let
                    updatePort port =
                        if port.id.portName == conn.to.portName then
                            { port | connectedTo = Nothing }
                        else
                            port
                    updatedInputs = Dict.map (\_ -> updatePort) node.inputs
                in
                { node | inputs = updatedInputs }
            else
                node
        updatedNodes = Dict.map (\_ -> updateInputPort) graph.nodes
    in
    { graph
        | connections = updatedConnections
        , nodes = updatedNodes
    }

canConnect : DSPGraph -> PortId -> PortId -> Bool
canConnect graph fromPort toPort =
    if fromPort.nodeId == toPort.nodeId then
        False
    else
        let
            fromNode = Dict.get fromPort.nodeId graph.nodes
            toNode = Dict.get toPort.nodeId graph.nodes
        in
        case (fromNode, toNode) of
            (Just fn, Just tn) ->
                let
                    fromPortData = Dict.get fromPort.portName fn.outputs
                    toPortData = Dict.get toPort.portName tn.inputs
                in
                case (fromPortData, toPortData) of
                    (Just fp, Just tp) ->
                        fp.dataType == tp.dataType

                    _ ->
                        False

            _ ->
                False

findNodeType : List NodeType -> String -> Maybe NodeType
findNodeType types op =
    List.head (List.filter (\t -> t.op == op) types)

createNode : NodeId -> NodeType -> (Float, Float) -> DSPNode
createNode nodeId nodeType pos =
    let
        outputDataType =
            case List.head nodeType.outputs of
                Just portDef -> portDef.dataType
                Nothing -> DoubleT
        inputDataType =
            case List.head nodeType.inputs of
                Just portDef -> portDef.dataType
                Nothing -> outputDataType
        dataType =
            if nodeType.op == "input" || nodeType.op == "output" || nodeType.op == "const" then
                outputDataType
            else if not (List.isEmpty nodeType.inputs) then
                (List.head nodeType.inputs |> Maybe.map .dataType) |> Maybe.withDefault DoubleT
            else
                outputDataType
        createInputPort portDef =
            ( portDef.name
            , { id = { nodeId = nodeId, portName = portDef.name }
              , connectedTo = Nothing
              , dataType = portDef.dataType
              }
            )
        createOutputPort portDef =
            ( portDef.name
            , { id = { nodeId = nodeId, portName = portDef.name }
              , connectedTo = Nothing
              , dataType = portDef.dataType
              }
            )
        inputs = Dict.fromList (List.map createInputPort nodeType.inputs)
        outputs = Dict.fromList (List.map createOutputPort nodeType.outputs)
        params = Dict.fromList (List.map (\p -> (p.name, p.defaultValue)) nodeType.params)
    in
    { id = nodeId
    , op = nodeType.op
    , name = nodeType.name
    , nodeType = dataType
    , position = pos
    , inputs = inputs
    , outputs = outputs
    , params = params
    , isSelected = False
    }

findMaxNodeId : Dict NodeId DSPNode -> Int
findMaxNodeId nodes =
    let
        ids = Dict.keys nodes
        parseId idStr =
            case String.split "_" idStr of
                [_, numStr] ->
                    String.toInt numStr |> Maybe.withDefault 0
                _ ->
                    0
    in
    List.maximum (List.map parseId ids) |> Maybe.withDefault 0

type alias CompilationResultData =
    { success : Bool
    , llvmIR : Maybe String
    , error : Maybe String
    }

type alias ExecutionResultData =
    { success : Bool
    , output : String
    , error : Maybe String
    , timing : Float
    }

type alias LLVMStatusData =
    { status : String
    , message : Maybe String
    }

compilationResultDecoder : D.Decoder CompilationResultData
compilationResultDecoder =
    D.map3 CompilationResultData
        (D.field "success" D.bool)
        (D.maybe (D.field "llvmIR" D.string))
        (D.maybe (D.field "error" D.string))

executionResultDecoder : D.Decoder ExecutionResultData
executionResultDecoder =
    D.map4 ExecutionResultData
        (D.field "success" D.bool)
        (D.field "output" D.string)
        (D.maybe (D.field "error" D.string))
        (D.field "timing" D.float)

llvmStatusDecoder : D.Decoder LLVMStatusData
llvmStatusDecoder =
    D.map2 LLVMStatusData
        (D.field "status" D.string)
        (D.maybe (D.field "message" D.string))

decodeDSPGraph : D.Decoder DSPGraph
decodeDSPGraph =
    D.map4 DSPGraph
        (D.field "nodes" (D.dict decodeDSPNode))
        (D.field "connections" (D.list decodeConnection))
        (D.field "inputTypes" (D.dict decodeDataType))
        (D.field "outputTypes" (D.dict decodeDataType))

decodeDSPNode : D.Decoder DSPNode
decodeDSPNode =
    D.map9 DSPNode
        (D.field "id" D.string)
        (D.field "op" D.string)
        (D.succeed "")
        (D.field "type" decodeDataType)
        (D.field "position" decodePosition)
        (D.field "inputs" (D.dict decodePort))
        (D.field "outputs" (D.dict decodeOutputPort))
        (D.field "params" (D.dict D.string))
        (D.succeed False)

decodePosition : D.Decoder (Float, Float)
decodePosition =
    D.map2 (\x y -> (x, y))
        (D.field "x" D.float)
        (D.field "y" D.float)

decodePort : D.Decoder Port
decodePort =
    D.lazy (\() ->
        D.map3 Port
            (D.field "id" decodePortId)
            (D.maybe (D.field "connectedTo" decodePortId))
            (D.field "dataType" decodeDataType)
    )

decodeOutputPort : D.Decoder Port
decodeOutputPort =
    D.map3 Port
        decodePortId
        (D.succeed Nothing)
        (D.succeed DoubleT)

subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ graphImported (\v -> GraphImported v)
        , compilationResult CompilationResult
        , executionResult ExecutionResult
        , llvmStatus LLVMStatus
        ]

loadExample : String -> Maybe DSPGraph
loadExample name =
    case name of
        "fir" -> Just exampleFIRGraph
        "fft" -> Just exampleFFTGraph
        "butterfly" -> Just exampleButterflyGraph
        "biquad" -> Just exampleBiquadGraph
        _ -> Nothing

exampleFIRGraph : DSPGraph
exampleFIRGraph =
    let
        inputNode = createNode "node_input1" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "input")) (100, 200)
        firNode = createNode "node_fir1" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "fir")) (300, 200)
        outputNode = createNode "node_output1" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "output")) (500, 200)
        updatedFir = { firNode | params = Dict.insert "taps" "[0.1,0.2,0.4,0.2,0.1]" firNode.params }
        conn1 = { from = { nodeId = "node_input1", portName = "out" }, to = { nodeId = "node_fir1", portName = "in" } }
        conn2 = { from = { nodeId = "node_fir1", portName = "out" }, to = { nodeId = "node_output1", portName = "in" } }
    in
    { nodes = Dict.fromList
        [ ("node_input1", { inputNode | params = Dict.insert "name" "signal" inputNode.params })
        , ("node_fir1", updatedFir)
        , ("node_output1", { outputNode | params = Dict.insert "name" "filtered" outputNode.params })
        ]
    , connections = [ conn1, conn2 ]
    , inputTypes = Dict.fromList [ ("signal", DoubleT) ]
    , outputTypes = Dict.fromList [ ("filtered", DoubleT) ]
    }

exampleFFTGraph : DSPGraph
exampleFFTGraph =
    let
        inputNode = createNode "node_input1" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "input")) (100, 200)
        fftNode = createNode "node_fft1" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "fft")) (300, 200)
        outputNode = createNode "node_output1" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "output")) (500, 200)
        updatedInput = { inputNode | nodeType = ComplexT, params = Dict.insert "name" "signal" inputNode.params }
        updatedFFT = { fftNode | nodeType = ComplexT }
        updatedOutput = { outputNode | nodeType = ComplexT, params = Dict.insert "name" "spectrum" outputNode.params }
        conn1 = { from = { nodeId = "node_input1", portName = "out" }, to = { nodeId = "node_fft1", portName = "in" } }
        conn2 = { from = { nodeId = "node_fft1", portName = "out" }, to = { nodeId = "node_output1", portName = "in" } }
    in
    { nodes = Dict.fromList
        [ ("node_input1", updatedInput)
        , ("node_fft1", updatedFFT)
        , ("node_output1", updatedOutput)
        ]
    , connections = [ conn1, conn2 ]
    , inputTypes = Dict.fromList [ ("signal", ComplexT) ]
    , outputTypes = Dict.fromList [ ("spectrum", ComplexT) ]
    }

exampleButterflyGraph : DSPGraph
exampleButterflyGraph =
    let
        inputA = createNode "node_input_a" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "input")) (100, 150)
        inputB = createNode "node_input_b" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "input")) (100, 250)
        inputW = createNode "node_input_w" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "input")) (100, 350)
        butterfly = createNode "node_butterfly1" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "butterfly")) (350, 250)
        output1 = createNode "node_output1" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "output")) (600, 150)
        output2 = createNode "node_output2" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "output")) (600, 350)
        updateInput n name = { n | nodeType = ComplexT, params = Dict.insert "name" name n.params }
        updateOutput n name = { n | nodeType = ComplexT, params = Dict.insert "name" name n.params }
        updatedButterfly = { butterfly | nodeType = ComplexT }
        conn1 = { from = { nodeId = "node_input_a", portName = "out" }, to = { nodeId = "node_butterfly1", portName = "a" } }
        conn2 = { from = { nodeId = "node_input_b", portName = "out" }, to = { nodeId = "node_butterfly1", portName = "b" } }
        conn3 = { from = { nodeId = "node_input_w", portName = "out" }, to = { nodeId = "node_butterfly1", portName = "w" } }
        conn4 = { from = { nodeId = "node_butterfly1", portName = "out1" }, to = { nodeId = "node_output1", portName = "in" } }
        conn5 = { from = { nodeId = "node_butterfly1", portName = "out2" }, to = { nodeId = "node_output2", portName = "in" } }
    in
    { nodes = Dict.fromList
        [ ("node_input_a", updateInput inputA "a")
        , ("node_input_b", updateInput inputB "b")
        , ("node_input_w", updateInput inputW "w")
        , ("node_butterfly1", updatedButterfly)
        , ("node_output1", updateOutput output1 "out1")
        , ("node_output2", updateOutput output2 "out2")
        ]
    , connections = [ conn1, conn2, conn3, conn4, conn5 ]
    , inputTypes = Dict.fromList [ ("a", ComplexT), ("b", ComplexT), ("w", ComplexT) ]
    , outputTypes = Dict.fromList [ ("out1", ComplexT), ("out2", ComplexT) ]
    }

exampleBiquadGraph : DSPGraph
exampleBiquadGraph =
    let
        inputNode = createNode "node_input1" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "input")) (100, 200)
        biquadNode = createNode "node_biquad1" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "biquad")) (300, 200)
        outputNode = createNode "node_output1" (Maybe.withDefault defaultNodeType (findNodeType availableNodeTypes "output")) (500, 200)
        updatedInput = { inputNode | params = Dict.insert "name" "signal" inputNode.params }
        updatedOutput = { outputNode | params = Dict.insert "name" "filtered" outputNode.params }
        conn1 = { from = { nodeId = "node_input1", portName = "out" }, to = { nodeId = "node_biquad1", portName = "in" } }
        conn2 = { from = { nodeId = "node_biquad1", portName = "out" }, to = { nodeId = "node_output1", portName = "in" } }
    in
    { nodes = Dict.fromList
        [ ("node_input1", updatedInput)
        , ("node_biquad1", biquadNode)
        , ("node_output1", updatedOutput)
        ]
    , connections = [ conn1, conn2 ]
    , inputTypes = Dict.fromList [ ("signal", DoubleT) ]
    , outputTypes = Dict.fromList [ ("filtered", DoubleT) ]
    }

defaultNodeType : NodeType
defaultNodeType =
    Maybe.withDefault (Maybe.withDefault (List.head availableNodeTypes |> Maybe.withDefault defaultNodeType) (findNodeType availableNodeTypes "add")) (findNodeType availableNodeTypes "add")

snapToGrid : (Float, Float) -> Float -> (Float, Float)
snapToGrid (x, y) gridSize =
    ( toFloat (round (x / gridSize)) * gridSize
    , toFloat (round (y / gridSize)) * gridSize
    )
