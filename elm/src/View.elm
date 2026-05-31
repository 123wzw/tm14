module View exposing (..)

import Model exposing (..)
import Update exposing (Msg(..))
import Dict exposing (Dict)
import List
import Maybe
import Html exposing (Html, div, button, text, span, h3, label, input, select, option)
import Html.Attributes exposing (class, style, type_, value, placeholder, selected)
import Html.Events exposing (onClick, onMouseDown, onMouseUp, onInput, on)
import Svg exposing (Svg, svg, g, path, circle, text_, marker, defs, line, polygon)
import Svg.Attributes exposing (..)
import Svg.Events exposing (onMouseDown, onMouseUp)
import Color exposing (Color)
import Color.Convert exposing (colorToCssRgba)

view : Model -> Html Msg
view model =
    div [ class "app" ]
        [ viewToolbar model
        , viewCanvasContainer model
        , viewConsole model
        ]

viewToolbar : Model -> Html Msg
viewToolbar model =
    div [ class "toolbar" ]
        [ button [ onClick Compile ] [ text "▶ 编译并运行" ]
        , button [ onClick ExportGraph ] [ text "💾 导出" ]
        , button [ onClick ImportGraph ] [ text "📂 导入" ]
        , button [ onClick ClearCanvas ] [ text "🗑 清空" ]
        , viewExampleButtons
        , viewZoomControls
        , viewLLVMStatus model.llvmStatus
        ]

viewExampleButtons : Html Msg
viewExampleButtons =
    span [ style "margin-left" "auto", style "display" "flex", style "gap" "8px" ]
        [ button [ onClick (LoadExample "fir") ] [ text "FIR 示例" ]
        , button [ onClick (LoadExample "fft") ] [ text "FFT 示例" ]
        , button [ onClick (LoadExample "butterfly") ] [ text "蝶形示例" ]
        , button [ onClick (LoadExample "biquad") ] [ text "Biquad 示例" ]
        ]

viewZoomControls : Html Msg
viewZoomControls =
    span [ style "display" "flex", style "gap" "4px", style "margin-left" "16px" ]
        [ button [ onClick ZoomOut ] [ text "-" ]
        , button [ onClick ResetZoom ] [ text "100%" ]
        , button [ onClick ZoomIn ] [ text "+" ]
        ]

viewLLVMStatus : LLVMStatus -> Html Msg
viewLLVMStatus status =
    let
        (color, message) =
            case status of
                LLVMReady -> ("#00ff88", "LLVM 就绪")
                LLVMLoading -> ("#ffa502", "LLVM 加载中...")
                LLVMWarning msg -> ("#ffa502", "⚠ " ++ msg)
                LLVMError msg -> ("#ff4757", "❌ " ++ msg)
    in
    span [ style "color" color, style "margin-left" "16px", style "font-size" "12px" ]
        [ text message ]

viewCanvasContainer : Model -> Html Msg
viewCanvasContainer model =
    div [ class "canvas-container" ]
        [ viewNodePalette model
        , viewCanvas model
        ]

viewNodePalette : Model -> Html Msg
viewNodePalette model =
    div [ class "node-palette" ]
        [ h3 [] [ text "节点库" ]
        , div [] (List.map (viewPaletteItem model) (groupNodeTypes model.nodeTypes))
        ]

groupNodeTypes : List NodeType -> List (String, List NodeType)
groupNodeTypes types =
    [ ("输入/输出", List.filter (\t -> t.op == "input" || t.op == "output") types)
    , ("基本运算", List.filter (\t -> List.member t.op ["add", "sub", "mul", "div", "neg", "abs", "const"]) types)
    , ("数学函数", List.filter (\t -> List.member t.op ["sin", "cos", "sqrt", "exp", "log"]) types)
    , ("信号处理", List.filter (\t -> List.member t.op ["delay", "fir", "biquad", "integrator", "differentiator"]) types)
    , ("复数运算", List.filter (\t -> List.member t.op ["complex", "realPart", "imagPart", "conj"]) types)
    , ("傅里叶变换", List.filter (\t -> List.member t.op ["fft", "butterfly"]) types)
    ]

viewPaletteItem : Model -> (String, List NodeType) -> Html Msg
viewPaletteItem model (category, types) =
    div [ style "margin-bottom" "16px" ]
        [ div [ style "font-size" "11px", style "color" "#b8b8d1", style "margin-bottom" "8px", style "text-transform" "uppercase", style "letter-spacing" "0.5px" ]
            [ text category ]
        , div [] (List.map (viewPaletteNode model) types)
        ]

viewPaletteNode : Model -> NodeType -> Html Msg
viewPaletteNode model nodeType =
    div
        [ class "palette-item"
        , onMouseDown (PaletteDragStart nodeType.op model.mousePosition)
        ]
        [ span [ class "icon", style "color" (colorToCssRgba nodeType.color) ] [ text nodeType.icon ]
        , text nodeType.name
        ]

viewCanvas : Model -> Html Msg
viewCanvas model =
    div
        [ class "canvas-area"
        , onMouseMoveHandler
        , onMouseUpHandler
        ]
        [ svg
            [ width "100%"
            , height "100%"
            , Svg.Attributes.style "position: absolute; top: 0; left: 0;"
            ]
            [ defs []
                [ marker
                    [ id "arrowhead"
                    , markerWidth "10"
                    , markerHeight "10"
                    , refX "9"
                    , refY "3"
                    , orient "auto"
                    ]
                    [ polygon
                        [ points "0 0, 10 3, 0 6"
                        , fill "#e94560"
                        ]
                        []
                    ]
                ]
            , g [ transform (canvasTransform model) ]
                (List.concat
                    [ [ viewGrid model 20 ]
                    , List.map (viewConnection model) model.graph.connections
                    , [ viewTempConnection model ]
                    , List.map (viewNode model) (Dict.values model.graph.nodes)
                    ]
                )
            ]
        , viewPropertiesPanel model
        ]

canvasTransform : Model -> String
canvasTransform model =
    let
        (offsetX, offsetY) = model.canvasOffset
        zoom = model.zoom
    in
    "translate(" ++ String.fromFloat offsetX ++ "," ++ String.fromFloat offsetY ++ ") scale(" ++ String.fromFloat zoom ++ ")"

viewNode : Model -> DSPNode -> Svg Msg
viewNode model node =
    let
        (x, y) = node.position
        nodeType = findNodeType model.nodeTypes node.op
        nodeColor = Maybe.withDefault (Color.rgb 0.4 0.4 0.6) (Maybe.map .color nodeType)
        isSelected = model.selectedNode == Just node.id
        (nodeWidth, nodeHeight) = calculateNodeSize node
    in
    g
        [ transform ("translate(" ++ String.fromFloat x ++ "," ++ String.fromFloat y ++ ")")
        , Svg.Events.onMouseDown (NodeMouseDown node.id (0, 0))
        , onClick (SelectNode (Just node.id))
        ]
        [ rect
            [ width (String.fromFloat nodeWidth)
            , height (String.fromFloat nodeHeight)
            , rx "8"
            , ry "8"
            , fill (if isSelected then "#2a1a4a" else "#16213e")
            , stroke (if isSelected then "#e94560" else colorToCssRgba nodeColor)
            , strokeWidth (if isSelected then "3" else "2")
            , Svg.Attributes.style "cursor: move;"
            ]
            []
        , rect
            [ width (String.fromFloat nodeWidth)
            , height "32"
            , rx "8"
            , ry "8"
            , fill (colorToCssRgba nodeColor)
            , Svg.Attributes.style "pointer-events: none;"
            ]
            []
        , rect
            [ width (String.fromFloat nodeWidth)
            , height "24"
            , rx "8"
            , ry "8"
            , fill (colorToCssRgba nodeColor)
            , Svg.Attributes.style "pointer-events: none;"
            ]
            []
        , text_
            [ x "12"
            , y "20"
            , fill "#ffffff"
            , fontSize "13"
            , fontWeight "bold"
            , Svg.Attributes.style "pointer-events: none;"
            ]
            [ Svg.text (Maybe.withDefault node.name (Maybe.map .name nodeType)) ]
        , text_
            [ x "12"
            , y "44"
            , fill "#b8b8d1"
            , fontSize "10"
            , Svg.Attributes.style "pointer-events: none;"
            ]
            [ Svg.text (dataTypeToString node.nodeType) ]
        , g [] (viewInputPorts model node nodeHeight)
        , g [] (viewOutputPorts model node nodeHeight)
        , if isSelected then
            viewDeleteButton node nodeWidth nodeHeight
          else
            g [] []
        ]

calculateNodeSize : DSPNode -> (Float, Float)
calculateNodeSize node =
    let
        inputCount = Dict.size node.inputs
        outputCount = Dict.size node.outputs
        maxPorts = max inputCount outputCount
        baseHeight = 60
        portSpacing = 30
        portsHeight = toFloat (maxPorts - 1) * portSpacing
        height = max baseHeight (baseHeight + portsHeight)
        width = 160
    in
    (width, height)

viewInputPorts : Model -> DSPNode -> Float -> List (Svg Msg)
viewInputPorts model node nodeHeight =
    let
        ports = Dict.toList node.inputs
        portCount = List.length ports
        spacing = nodeHeight / toFloat (portCount + 1)
    in
    List.indexedMap
        (\i (name, port) ->
            let
                y = spacing * toFloat (i + 1)
                nodeType = findNodeType model.nodeTypes node.op
                portDef = Maybe.andThen (\nt -> List.head (List.filter (\p -> p.name == name) nt.inputs)) nodeType
                portColor = Maybe.withDefault DoubleT (Maybe.map .dataType portDef) |> portTypeColor
            in
            g []
                [ circle
                    [ cx "-7"
                    , cy (String.fromFloat y)
                    , r "7"
                    , fill portColor
                    , stroke "#16213e"
                    , strokeWidth "2"
                    , Svg.Attributes.style "cursor: crosshair;"
                    , Svg.Events.onMouseUp (PortMouseUp port.id)
                    ]
                    []
                , text_
                    [ x "-45"
                    , y (String.fromFloat (y + 4))
                    , fill "#b8b8d1"
                    , fontSize "10"
                    , textAnchor "end"
                    , Svg.Attributes.style "pointer-events: none;"
                    ]
                    [ Svg.text (Maybe.withDefault name (Maybe.map .label portDef)) ]
                ]
        )
        ports

viewOutputPorts : Model -> DSPNode -> Float -> List (Svg Msg)
viewOutputPorts model node nodeHeight =
    let
        ports = Dict.toList node.outputs
        portCount = List.length ports
        spacing = nodeHeight / toFloat (portCount + 1)
    in
    List.indexedMap
        (\i (name, port) ->
            let
                y = spacing * toFloat (i + 1)
                nodeType = findNodeType model.nodeTypes node.op
                portDef = Maybe.andThen (\nt -> List.head (List.filter (\p -> p.name == name) nt.outputs)) nodeType
                portColor = Maybe.withDefault DoubleT (Maybe.map .dataType portDef) |> portTypeColor
            in
            g []
                [ circle
                    [ cx "167"
                    , cy (String.fromFloat y)
                    , r "7"
                    , fill portColor
                    , stroke "#16213e"
                    , strokeWidth "2"
                    , Svg.Attributes.style "cursor: crosshair;"
                    , Svg.Events.onMouseDown (PortMouseDown port.id (167, y))
                    ]
                    []
                , text_
                    [ x "182"
                    , y (String.fromFloat (y + 4))
                    , fill "#b8b8d1"
                    , fontSize "10"
                    , Svg.Attributes.style "pointer-events: none;"
                    ]
                    [ Svg.text (Maybe.withDefault name (Maybe.map .label portDef)) ]
                ]
        )
        ports

portTypeColor : DataType -> String
portTypeColor dt =
    case dt of
        FloatT -> "#ff6b6b"
        DoubleT -> "#e94560"
        Int32T -> "#ffa502"
        ComplexT -> "#5352ed"

viewDeleteButton : DSPNode -> Float -> Float -> Svg Msg
viewDeleteButton node width height =
    g
        [ transform ("translate(" ++ String.fromFloat (width - 20) ++ ", 8)")
        , Svg.Events.onClick (DeleteNode node.id)
        ]
        [ circle
            [ r "10"
            , fill "#1a1a2e"
            , stroke "#e94560"
            , strokeWidth "2"
            , Svg.Attributes.style "cursor: pointer;"
            ]
            []
        , text_
            [ x "0"
            , y "4"
            , fill "#e94560"
            , fontSize "12"
            , fontWeight "bold"
            , textAnchor "middle"
            , Svg.Attributes.style "pointer-events: none;"
            ]
            [ Svg.text "×" ]
        ]

viewConnection : Model -> Connection -> Svg Msg
viewConnection model conn =
    case (getPortPosition model conn.from, getPortPosition model conn.to) of
        (Just (x1, y1), Just (x2, y2)) ->
            let
                pathData = connectionPath x1 y1 x2 y2
            in
            g [ class "connection-line" ]
                [ path
                    [ d pathData
                    , fill "none"
                    , stroke "#e94560"
                    , strokeWidth "3"
                    , markerEnd "url(#arrowhead)"
                    ]
                    []
                , path
                    [ d pathData
                    , fill "none"
                    , stroke "transparent"
                    , strokeWidth "15"
                    , Svg.Attributes.style "cursor: pointer;"
                    , onClick (RemoveConnection conn)
                    ]
                    []
                ]

        _ ->
            g [] []

viewTempConnection : Model -> Svg Msg
viewTempConnection model =
    case model.dragState of
        DraggingConnection fromPort (startX, startY) ->
            case getPortPosition model fromPort of
                Just (x1, y1) ->
                    let
                        (canvasX, canvasY) = model.canvasOffset
                        (mouseX, mouseY) = model.mousePosition
                        x2 = (mouseX - canvasX) / model.zoom
                        y2 = (mouseY - canvasY) / model.zoom
                        pathData = connectionPath x1 y1 x2 y2
                    in
                    path
                        [ d pathData
                        , fill "none"
                        , stroke "#e94560"
                        , strokeWidth "2"
                        , strokeDasharray "5,5"
                        , opacity "0.7"
                        ]
                        []

                _ ->
                    g [] []

        _ ->
            g [] []

connectionPath : Float -> Float -> Float -> Float -> String
connectionPath x1 y1 x2 y2 =
    let
        dx = x2 - x1
        dy = y2 - y1
        dist = sqrt (dx * dx + dy * dy)
        baseOffset = min (dist * 0.5) 100
        verticalBias = abs dy / max 1 dist
        controlOffsetX = baseOffset * (1 - verticalBias * 0.3)
        controlOffsetY = dy * 0.15
    in
    "M " ++ String.fromFloat x1 ++ " " ++ String.fromFloat y1 ++
    " C " ++ String.fromFloat (x1 + controlOffsetX) ++ " " ++ String.fromFloat (y1 + controlOffsetY) ++
    ", " ++ String.fromFloat (x2 - controlOffsetX) ++ " " ++ String.fromFloat (y2 - controlOffsetY) ++
    ", " ++ String.fromFloat x2 ++ " " ++ String.fromFloat y2

viewGrid : Model -> Float -> Svg Msg
viewGrid model gridSize =
    let
        canvasWidth = 2000
        canvasHeight = 1500
        majorGridInterval = 5
        lines =
            List.concat
                [ List.range 0 (floor (canvasWidth / gridSize))
                    |> List.map (\i ->
                        let
                            x = toFloat i * gridSize
                            isMajor = modBy majorGridInterval i == 0
                            opacity = if isMajor then 0.15 else 0.05
                        in
                        line
                            [ x1 (String.fromFloat x)
                            , y1 "0"
                            , x2 (String.fromFloat x)
                            , y2 (String.fromFloat canvasHeight)
                            , stroke "#b8b8d1"
                            , strokeWidth (if isMajor then "1" else "0.5")
                            , opacity (String.fromFloat opacity)
                            ]
                            []
                      )
                , List.range 0 (floor (canvasHeight / gridSize))
                    |> List.map (\i ->
                        let
                            y = toFloat i * gridSize
                            isMajor = modBy majorGridInterval i == 0
                            opacity = if isMajor then 0.15 else 0.05
                        in
                        line
                            [ x1 "0"
                            , y1 (String.fromFloat y)
                            , x2 (String.fromFloat canvasWidth)
                            , y2 (String.fromFloat y)
                            , stroke "#b8b8d1"
                            , strokeWidth (if isMajor then "1" else "0.5")
                            , opacity (String.fromFloat opacity)
                            ]
                            []
                      )
                ]
    in
    g [] lines

getPortPosition : Model -> PortId -> Maybe (Float, Float)
getPortPosition model portId =
    case Dict.get portId.nodeId model.graph.nodes of
        Just node ->
            let
                (nodeX, nodeY) = node.position
                (nodeWidth, nodeHeight) = calculateNodeSize node
            in
            if Dict.member portId.portName node.inputs then
                let
                    ports = Dict.toList node.inputs
                    portCount = List.length ports
                    spacing = nodeHeight / toFloat (portCount + 1)
                    index = List.indexedMap (\i (n, _) -> (n, i)) ports
                        |> List.filter (\(n, _) -> n == portId.portName)
                        |> List.head
                        |> Maybe.map Tuple.second
                        |> Maybe.withDefault 0
                    y = nodeY + spacing * toFloat (index + 1)
                in
                Just (nodeX - 7, y)
            else if Dict.member portId.portName node.outputs then
                let
                    ports = Dict.toList node.outputs
                    portCount = List.length ports
                    spacing = nodeHeight / toFloat (portCount + 1)
                    index = List.indexedMap (\i (n, _) -> (n, i)) ports
                        |> List.filter (\(n, _) -> n == portId.portName)
                        |> List.head
                        |> Maybe.map Tuple.second
                        |> Maybe.withDefault 0
                    y = nodeY + spacing * toFloat (index + 1)
                in
                Just (nodeX + 167, y)
            else
                Nothing

        Nothing ->
            Nothing

viewPropertiesPanel : Model -> Html Msg
viewPropertiesPanel model =
    case model.selectedNode of
        Just nodeId ->
            case Dict.get nodeId model.graph.nodes of
                Just node ->
                    let
                        nodeType = findNodeType model.nodeTypes node.op
                    in
                    div
                        [ style "position" "absolute"
                        , style "top" "20px"
                        , style "right" "20px"
                        , style "background" "#16213e"
                        , style "border" "2px solid #0f3460"
                        , style "border-radius" "8px"
                        , style "padding" "16px"
                        , style "width" "280px"
                        , style "z-index" "100"
                        ]
                        [ h3
                            [ style "color" "#e94560"
                            , style "margin" "0 0 16px 0"
                            , style "font-size" "14px"
                            ]
                            [ text ("属性: " ++ node.name) ]
                        , div [] (viewNodeProperties node nodeType)
                        ]

                Nothing ->
                    div [] []

        Nothing ->
            div [] []

viewNodeProperties : DSPNode -> Maybe NodeType -> List (Html Msg)
viewNodeProperties node nodeType =
    case nodeType of
        Just nt ->
            List.map (viewParamInput node) nt.params

        Nothing ->
            []

viewParamInput : DSPNode -> ParamDef -> Html Msg
viewParamInput node paramDef =
    let
        currentValue = Maybe.withDefault paramDef.defaultValue (Dict.get paramDef.name node.params)
    in
    div [ style "margin-bottom" "12px" ]
        [ label
            [ style "display" "block"
            , style "color" "#b8b8d1"
            , style "font-size" "12px"
            , style "margin-bottom" "4px"
            ]
            [ text paramDef.label ]
        , case paramDef.paramType of
            StringParam ->
                input
                    [ type_ "text"
                    , value currentValue
                    , onInput (UpdateParam node.id paramDef.name)
                    , style "width" "100%"
                    , style "padding" "8px"
                    , style "background" "#0f3460"
                    , style "border" "1px solid #533483"
                    , style "border-radius" "4px"
                    , style "color" "#eaeaea"
                    ]
                    []

            NumberParam ->
                input
                    [ type_ "number"
                    , value currentValue
                    , onInput (UpdateParam node.id paramDef.name)
                    , style "width" "100%"
                    , style "padding" "8px"
                    , style "background" "#0f3460"
                    , style "border" "1px solid #533483"
                    , style "border-radius" "4px"
                    , style "color" "#eaeaea"
                    ]
                    []

            BooleanParam ->
                select
                    [ onInput (UpdateParam node.id paramDef.name)
                    , style "width" "100%"
                    , style "padding" "8px"
                    , style "background" "#0f3460"
                    , style "border" "1px solid #533483"
                    , style "border-radius" "4px"
                    , style "color" "#eaeaea"
                    ]
                    [ option [ value "true", selected (currentValue == "true") ] [ text "true" ]
                    , option [ value "false", selected (currentValue == "false") ] [ text "false" ]
                    ]

            SelectParam options ->
                select
                    [ onInput (UpdateParam node.id paramDef.name)
                    , style "width" "100%"
                    , style "padding" "8px"
                    , style "background" "#0f3460"
                    , style "border" "1px solid #533483"
                    , style "border-radius" "4px"
                    , style "color" "#eaeaea"
                    ]
                    (List.map (\opt -> option [ value opt, selected (currentValue == opt) ] [ text opt ]) options)
        ]

viewConsole : Model -> Html Msg
viewConsole model =
    div [ class "console" ]
        [ div [ class "console-header" ]
            [ div [ class "console-tabs" ]
                [ viewConsoleTab model ConsoleErrors "错误"
                , viewConsoleTab model ConsoleIR "LLVM IR"
                , viewConsoleTab model ConsoleOutput "输出"
                ]
            , span [ style "color" "#b8b8d1", style "font-size" "11px" ]
                [ text (String.fromInt (Dict.size model.graph.nodes) ++ " 节点, " ++
                        String.fromInt (List.length model.graph.connections) ++ " 连接")
                ]
            ]
        , pre
            [ class "console-content"
            , classList
                [ ("error", model.consoleTab == ConsoleErrors && not (List.isEmpty model.consoleErrors))
                , ("info", model.consoleTab == ConsoleOutput)
                ]
            ]
            [ text model.consoleContent ]
        ]

viewConsoleTab : Model -> ConsoleTab -> String -> Html Msg
viewConsoleTab model tab label =
    div
        [ class "console-tab"
        , classList [ ("active", model.consoleTab == tab) ]
        , onClick (SetConsoleTab tab)
        ]
        [ text label ]

onMouseMoveHandler : Html.Attribute Msg
onMouseMoveHandler =
    on "mousemove"
        (D.map2 (\x y -> MouseMove (x, y))
            (D.field "clientX" D.float)
            (D.field "clientY" D.float)
        )

onMouseUpHandler : Html.Attribute Msg
onMouseUpHandler =
    on "mouseup" (D.succeed MouseUp)

classList : List (String, Bool) -> Html.Attribute msg
classList classes =
    classes
        |> List.filter Tuple.second
        |> List.map Tuple.first
        |> String.join " "
        |> class
