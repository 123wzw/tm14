module Model exposing (..)

import Dict exposing (Dict)
import Json.Decode as D
import Json.Encode as E
import Color exposing (Color)

type alias NodeId = String

type alias PortId =
    { nodeId : NodeId
    , portName : String
    }

type DataType
    = FloatT
    | DoubleT
    | Int32T
    | ComplexT

type alias NodeType =
    { op : String
    , name : String
    , icon : String
    , inputs : List PortDef
    , outputs : List PortDef
    , params : List ParamDef
    , color : Color
    }

type alias PortDef =
    { name : String
    , label : String
    , dataType : DataType
    }

type alias ParamDef =
    { name : String
    , label : String
    , defaultValue : String
    , paramType : ParamType
    }

type ParamType
    = StringParam
    | NumberParam
    | BooleanParam
    | SelectParam (List String)

type alias Port =
    { id : PortId
    , connectedTo : Maybe PortId
    , dataType : DataType
    }

type alias DSPNode =
    { id : NodeId
    , op : String
    , name : String
    , nodeType : DataType
    , position : (Float, Float)
    , inputs : Dict String Port
    , outputs : Dict String Port
    , params : Dict String String
    , isSelected : Bool
    }

type alias Connection =
    { from : PortId
    , to : PortId
    }

type alias DSPGraph =
    { nodes : Dict NodeId DSPNode
    , connections : List Connection
    , inputTypes : Dict String DataType
    , outputTypes : Dict String DataType
    }

type DragState
    = NoDrag
    | DraggingNode NodeId (Float, Float)
    | DraggingConnection PortId (Float, Float)
    | DraggingPalette String (Float, Float)

type ConsoleTab
    = ConsoleErrors
    | ConsoleIR
    | ConsoleOutput

type alias Model =
    { graph : DSPGraph
    , dragState : DragState
    , selectedNode : Maybe NodeId
    , mousePosition : (Float, Float)
    , canvasOffset : (Float, Float)
    , zoom : Float
    , consoleTab : ConsoleTab
    , consoleContent : String
    , consoleErrors : List String
    , llvmIR : String
    , executionOutput : String
    , llvmStatus : LLVMStatus
    , nodeTypes : List NodeType
    , nextNodeId : Int
    }

type LLVMStatus
    = LLVMReady
    | LLVMLoading
    | LLVMWarning String
    | LLVMError String

initialModel : Model
initialModel =
    { graph =
        { nodes = Dict.empty
        , connections = []
        , inputTypes = Dict.empty
        , outputTypes = Dict.empty
        }
    , dragState = NoDrag
    , selectedNode = Nothing
    , mousePosition = (0, 0)
    , canvasOffset = (200, 0)
    , zoom = 1.0
    , consoleTab = ConsoleIR
    , consoleContent = ""
    , consoleErrors = []
    , llvmIR = ""
    , executionOutput = ""
    , llvmStatus = LLVMLoading
    , nodeTypes = availableNodeTypes
    , nextNodeId = 1
    }

availableNodeTypes : List NodeType
availableNodeTypes =
    [ { op = "input"
      , name = "Input"
      , icon = "▶"
      , inputs = []
      , outputs = [ PortDef "out" "Output" DoubleT ]
      , params = [ ParamDef "name" "Name" "in" StringParam ]
      , color = Color.rgb 0.2 0.8 0.4
      }
    , { op = "output"
      , name = "Output"
      , icon = "◀"
      , inputs = [ PortDef "in" "Input" DoubleT ]
      , outputs = []
      , params = [ ParamDef "name" "Name" "out" StringParam ]
      , color = Color.rgb 0.9 0.3 0.3
      }
    , { op = "const"
      , name = "Constant"
      , icon = "◼"
      , inputs = []
      , outputs = [ PortDef "out" "Value" DoubleT ]
      , params = [ ParamDef "value" "Value" "0.0" NumberParam ]
      , color = Color.rgb 0.5 0.5 0.8
      }
    , { op = "add"
      , name = "Add"
      , icon = "+"
      , inputs = [ PortDef "a" "A" DoubleT, PortDef "b" "B" DoubleT ]
      , outputs = [ PortDef "out" "A+B" DoubleT ]
      , params = []
      , color = Color.rgb 0.4 0.6 0.9
      }
    , { op = "sub"
      , name = "Subtract"
      , icon = "−"
      , inputs = [ PortDef "a" "A" DoubleT, PortDef "b" "B" DoubleT ]
      , outputs = [ PortDef "out" "A-B" DoubleT ]
      , params = []
      , color = Color.rgb 0.4 0.6 0.9
      }
    , { op = "mul"
      , name = "Multiply"
      , icon = "×"
      , inputs = [ PortDef "a" "A" DoubleT, PortDef "b" "B" DoubleT ]
      , outputs = [ PortDef "out" "A×B" DoubleT ]
      , params = []
      , color = Color.rgb 0.4 0.6 0.9
      }
    , { op = "div"
      , name = "Divide"
      , icon = "÷"
      , inputs = [ PortDef "a" "A" DoubleT, PortDef "b" "B" DoubleT ]
      , outputs = [ PortDef "out" "A÷B" DoubleT ]
      , params = []
      , color = Color.rgb 0.4 0.6 0.9
      }
    , { op = "neg"
      , name = "Negate"
      , icon = "−x"
      , inputs = [ PortDef "in" "Input" DoubleT ]
      , outputs = [ PortDef "out" "-x" DoubleT ]
      , params = []
      , color = Color.rgb 0.6 0.4 0.9
      }
    , { op = "delay"
      , name = "Delay"
      , icon = "⏱"
      , inputs = [ PortDef "in" "Input" DoubleT ]
      , outputs = [ PortDef "out" "Delayed" DoubleT ]
      , params = [ ParamDef "delay" "Delay" "1" NumberParam ]
      , color = Color.rgb 0.9 0.6 0.2
      }
    , { op = "fir"
      , name = "FIR Filter"
      , icon = "≋"
      , inputs = [ PortDef "in" "Input" DoubleT ]
      , outputs = [ PortDef "out" "Filtered" DoubleT ]
      , params = [ ParamDef "taps" "Taps" "[0.25,0.25,0.25,0.25]" StringParam ]
      , color = Color.rgb 0.3 0.7 0.7
      }
    , { op = "sin"
      , name = "Sine"
      , icon = "∿"
      , inputs = [ PortDef "in" "Input" DoubleT ]
      , outputs = [ PortDef "out" "sin(x)" DoubleT ]
      , params = []
      , color = Color.rgb 0.7 0.5 0.3
      }
    , { op = "cos"
      , name = "Cosine"
      , icon = "⌒"
      , inputs = [ PortDef "in" "Input" DoubleT ]
      , outputs = [ PortDef "out" "cos(x)" DoubleT ]
      , params = []
      , color = Color.rgb 0.7 0.5 0.3
      }
    , { op = "sqrt"
      , name = "Square Root"
      , icon = "√"
      , inputs = [ PortDef "in" "Input" DoubleT ]
      , outputs = [ PortDef "out" "√x" DoubleT ]
      , params = []
      , color = Color.rgb 0.7 0.5 0.3
      }
    , { op = "abs"
      , name = "Absolute"
      , icon = "|x|"
      , inputs = [ PortDef "in" "Input" DoubleT ]
      , outputs = [ PortDef "out" "|x|" DoubleT ]
      , params = []
      , color = Color.rgb 0.7 0.5 0.3
      }
    , { op = "complex"
      , name = "Complex"
      , icon = "ℂ"
      , inputs = [ PortDef "real" "Real" DoubleT, PortDef "imag" "Imag" DoubleT ]
      , outputs = [ PortDef "out" "Complex" ComplexT ]
      , params = []
      , color = Color.rgb 0.5 0.3 0.7
      }
    , { op = "realPart"
      , name = "Real Part"
      , icon = "Re"
      , inputs = [ PortDef "in" "Complex" ComplexT ]
      , outputs = [ PortDef "out" "Real" DoubleT ]
      , params = []
      , color = Color.rgb 0.5 0.3 0.7
      }
    , { op = "imagPart"
      , name = "Imag Part"
      , icon = "Im"
      , inputs = [ PortDef "in" "Complex" ComplexT ]
      , outputs = [ PortDef "out" "Imag" DoubleT ]
      , params = []
      , color = Color.rgb 0.5 0.3 0.7
      }
    , { op = "butterfly"
      , name = "Butterfly"
      , icon = "⋈"
      , inputs =
          [ PortDef "a" "A" ComplexT
          , PortDef "b" "B" ComplexT
          , PortDef "w" "Twiddle" ComplexT
          ]
      , outputs =
          [ PortDef "out1" "A+B*W" ComplexT
          , PortDef "out2" "A-B*W" ComplexT
          ]
      , params = []
      , color = Color.rgb 0.8 0.3 0.6
      }
    , { op = "fft"
      , name = "FFT"
      , icon = "FFT"
      , inputs = [ PortDef "in" "Input" ComplexT ]
      , outputs = [ PortDef "out" "Spectrum" ComplexT ]
      , params =
          [ ParamDef "inverse" "Inverse" "false" BooleanParam
          , ParamDef "size" "Size" "8" (SelectParam [ "8", "16", "32", "64", "128", "256", "512", "1024" ])
          ]
      , color = Color.rgb 0.8 0.3 0.6
      }
    , { op = "biquad"
      , name = "Biquad"
      , icon = "IIR"
      , inputs = [ PortDef "in" "Input" DoubleT ]
      , outputs = [ PortDef "out" "Filtered" DoubleT ]
      , params =
          [ ParamDef "b0" "b0" "0.25" NumberParam
          , ParamDef "b1" "b1" "0.5" NumberParam
          , ParamDef "b2" "b2" "0.25" NumberParam
          , ParamDef "a1" "a1" "-0.5" NumberParam
          , ParamDef "a2" "a2" "0.25" NumberParam
          ]
      , color = Color.rgb 0.3 0.7 0.7
      }
    , { op = "integrator"
      , name = "Integrator"
      , icon = "∫"
      , inputs = [ PortDef "in" "Input" DoubleT ]
      , outputs = [ PortDef "out" "Integral" DoubleT ]
      , params = []
      , color = Color.rgb 0.9 0.6 0.2
      }
    , { op = "differentiator"
      , name = "Differentiator"
      , icon = "d/dt"
      , inputs = [ PortDef "in" "Input" DoubleT ]
      , outputs = [ PortDef "out" "Derivative" DoubleT ]
      , params = []
      , color = Color.rgb 0.9 0.6 0.2
      }
    ]

dataTypeToString : DataType -> String
dataTypeToString dt =
    case dt of
        FloatT -> "float"
        DoubleT -> "double"
        Int32T -> "int32"
        ComplexT -> "complex"

dataTypeFromString : String -> Maybe DataType
dataTypeFromString s =
    case s of
        "float" -> Just FloatT
        "double" -> Just DoubleT
        "int32" -> Just Int32T
        "complex" -> Just ComplexT
        _ -> Nothing

encodeDataType : DataType -> E.Value
encodeDataType = E.string << dataTypeToString

decodeDataType : D.Decoder DataType
decodeDataType =
    D.string |> D.andThen (\s ->
        case dataTypeFromString s of
            Just dt -> D.succeed dt
            Nothing -> D.fail ("Unknown data type: " ++ s)
    )

encodePortId : PortId -> E.Value
encodePortId pid =
    E.object
        [ ("node", E.string pid.nodeId)
        , ("port", E.string pid.portName)
        ]

decodePortId : D.Decoder PortId
decodePortId =
    D.map2 PortId
        (D.field "node" D.string)
        (D.field "port" D.string)

encodeConnection : Connection -> E.Value
encodeConnection conn =
    E.object
        [ ("from", encodePortId conn.from)
        , ("to", encodePortId conn.to)
        ]

decodeConnection : D.Decoder Connection
decodeConnection =
    D.map2 Connection
        (D.field "from" decodePortId)
        (D.field "to" decodePortId)

encodePort : Port -> E.Value
encodePort port =
    case port.connectedTo of
        Just pid -> encodePortId pid
        Nothing -> E.null

encodeDSPNode : DSPNode -> E.Value
encodeDSPNode node =
    E.object
        [ ("id", E.string node.id)
        , ("op", E.string node.op)
        , ("type", encodeDataType node.nodeType)
        , ("inputs", E.object (List.map (\(name, port) -> (name, encodePort port)) (Dict.toList node.inputs)))
        , ("outputs", E.object (List.map (\(name, port) -> (name, encodePortId port.id)) (Dict.toList node.outputs)))
        , ("params", E.object (List.map (\(k, v) -> (k, E.string v)) (Dict.toList node.params)))
        , ("position", E.object [ ("x", E.float (Tuple.first node.position)), ("y", E.float (Tuple.second node.position)) ])
        ]

encodeDSPGraph : DSPGraph -> E.Value
encodeDSPGraph graph =
    E.object
        [ ("nodes", E.list encodeDSPNode (Dict.values graph.nodes))
        , ("connections", E.list encodeConnection graph.connections)
        , ("inputTypes", E.object (List.map (\(k, v) -> (k, encodeDataType v)) (Dict.toList graph.inputTypes)))
        , ("outputTypes", E.object (List.map (\(k, v) -> (k, encodeDataType v)) (Dict.toList graph.outputTypes)))
        ]

compileRequest : DSPGraph -> E.Value
compileRequest graph =
    E.object
        [ ("graph", encodeDSPGraph graph)
        , ("optLevel", E.string "O2")
        ]
