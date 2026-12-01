port module Main exposing (main)

import App
import App.Stores
import Dict exposing (Dict)
import Effect
import Html
import Json.Encode
import Listen


port delivered : Json.Encode.Value -> Cmd msg


type alias Msg =
    String


type alias Model =
    { pending : Dict String { id : Int, callback : String -> Msg }
    , order : List String
    , nextId : Int
    , interpretations : Int
    }


main =
    App.app
        { init =
            \_ flags _ ->
                ( { pending = Dict.empty, order = [], nextId = 0, interpretations = 0 }
                , Effect.batch
                    [ Effect.CancelHttp "first"
                    , Effect.batch [ Effect.CancelHttp "second" ]
                    , if flags == Json.Encode.bool True then
                        Effect.PushUrl "wrap"

                      else
                        Effect.none
                    ]
                )
        , update =
            \_ msg model ->
                ( model
                , if msg == "delivered" then
                    Effect.SendToWorld
                        { portName = "delivered"
                        , toPort = delivered
                        , payload =
                            Json.Encode.object
                                [ ( "msg", Json.Encode.string msg )
                                , ( "pending", Json.Encode.int (Dict.size model.pending) )
                                , ( "callbacks"
                                  , model.pending
                                        |> Dict.values
                                        |> List.map (\pending -> pending.callback "response")
                                        |> Json.Encode.list Json.Encode.string
                                  )
                                , ( "interpretations", Json.Encode.int model.interpretations )
                                ]
                        }

                  else if msg == "batch" then
                    Effect.batch
                        [ Effect.CancelHttp "third"
                        , Effect.batch [ Effect.CancelHttp "fourth" ]
                        ]

                  else if msg == "wrap" then
                    Effect.PushUrl "wrap"

                  else
                    Effect.CancelHttp msg
                )
        , subscriptions = \_ _ -> Listen.none
        , view = \_ _ _ _ -> { title = "test", body = [ Html.text "test" ] }
        , toCmd = toCmd
        , toSub = \_ options _ -> Listen.toSubscription options
        , onUrlChange = \_ -> "url-change"
        , onUrlRequest = \_ -> "url-request"
        }



{- The test runner inserts the actual template's toCmd here, with only its
   fallback delegated to interpret. This tests the shipped batch implementation.
-}


interpret stores options model effect =
    let
        nextModel =
            { model | interpretations = model.interpretations + 1 }
    in
    case effect of
        Effect.CancelHttp name ->
            ( { nextModel
                | pending =
                    Dict.insert name
                        { id = model.nextId, callback = \response -> name ++ ":" ++ response }
                        model.pending
                , order = model.order ++ [ name ]
                , nextId = model.nextId + 1
              }
            , Cmd.none
            )

        Effect.PushUrl _ ->
            ( nextModel
            , Effect.toCmd options httpTarget (Effect.sendMsg (App.toRootMsg "delivered"))
            )

        _ ->
            ( nextModel, Effect.toCmd options httpTarget effect )


httpTarget _ =
    { headers = [], urlBase = "" }
