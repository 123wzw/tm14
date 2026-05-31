module Main exposing (main)

import Browser
import Browser.Events
import Html exposing (Html)
import Json.Decode as D
import Model exposing (Model, initialModel)
import Update exposing (Msg, update, subscriptions)
import View exposing (view)


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( initialModel, Cmd.none )
        , update = update
        , view = view
        , subscriptions = subscriptions
        }
