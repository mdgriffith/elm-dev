module Main exposing (main)

{-| -}

import App
import App.Page.Id
import App.Route
import App.Stores
import App.View
import App.View.Region
import Browser
import Data.Question
import Effect exposing (Effect)
import Effect.Nav
import Effect.Page
import Effect.Scroll
import Html
import Html.Attributes as Attr
import Http
import Listen
import Listen.DevServer
import Store.Projects
import Ui.Button
import Url
import WebComponents.Elm


type alias Model =
    { urlNotFound : Bool
    }


{-| -}
main : App.App Model Msg
main =
    App.app
        { init =
            \stores flags url ->
                let
                    ( initModel, initEffect ) =
                        loadUrl url { urlNotFound = False }
                in
                ( initModel
                , Effect.batch
                    [ initEffect

                    -- , Effect.Http.get "http://localhost:51213/health"
                    --     (Effect.Http.expectString HealthReceived)
                    ]
                )
        , onUrlRequest = UrlRequested
        , onUrlChange = UrlChanged
        , update = update
        , subscriptions =
            \stores model ->
                Listen.DevServer.listen (\_ -> SubscriptionIgnored) DevServerReceived
        , toCmd = toCmd
        , toSub = toSub
        , view =
            \stores toAppMsg model regions ->
                if model.urlNotFound then
                    -- Globally, this url was not found
                    { title = "Not found"
                    , body = [ Html.text "Not found", Ui.Button.view "Button" ]
                    }

                else
                    case regions.primary of
                        Nothing ->
                            { title = "Nothing"
                            , body = [ Html.text "" ]
                            }

                        Just (App.Loading _) ->
                            { title = "Loading"
                            , body = [ Html.text "Loading" ]
                            }

                        Just App.NotFound ->
                            { title = "Not found"
                            , body = [ Html.text "Not found" ]
                            }

                        Just (App.Error error) ->
                            -- error is a type you control that lives at App.Page.Error
                            { title = "Not found"
                            , body = [ Html.text "Not found" ]
                            }

                        Just (App.View page) ->
                            { title = page.title
                            , body =
                                [ viewChrome page.title page.body ]
                            }
        }


viewChrome : String -> Html.Html msg -> Html.Html msg
viewChrome title body =
    Html.div [ Attr.class "app-shell" ]
        [ Html.div [ Attr.class "app-titlebar", Attr.attribute "data-tauri-drag-region" "" ]
            [ Html.div [ Attr.class "app-titlebar-title", Attr.attribute "data-tauri-drag-region" "" ]
                [ Html.text title ]
            , Html.div [ Attr.class "app-window-controls" ]
                [ windowControl "minimize" "-"
                , windowControl "maximize" "+"
                , windowControl "close" "x"
                ]
            ]
        , Html.div [ Attr.class "app-content" ] [ body ]
        ]


windowControl : String -> String -> Html.Html msg
windowControl action label =
    Html.button
        [ Attr.class "app-window-control"
        , Attr.attribute "data-window-control" action
        , Attr.type_ "button"
        ]
        [ Html.text label ]


type Msg
    = UrlRequested Browser.UrlRequest
    | UrlChanged Url.Url
    | HealthReceived (Result Http.Error String)
    | DevServerReceived Listen.DevServer.Event
    | SubscriptionIgnored


{-| -}
update : App.Stores.Stores -> Msg -> Model -> ( Model, Effect Msg )
update stores msg model =
    case msg of
        SubscriptionIgnored ->
            ( model, Effect.none )

        UrlRequested (Browser.Internal url) ->
            ( model, Effect.Nav.pushUrl (Url.toString url) )

        UrlRequested (Browser.External urlStr) ->
            ( model, Effect.Nav.load urlStr )

        UrlChanged url ->
            loadUrl url model

        HealthReceived health ->
            ( model, Effect.none )

        DevServerReceived event ->
            case event of
                Listen.DevServer.ServerStatusUpdated server ->
                    ( model, Effect.none )

                Listen.DevServer.ProjectsStatusUpdated projects ->
                    ( model, Effect.none )

                _ ->
                    ( model, Effect.none )


{-| -}
loadUrl : Url.Url -> Model -> ( Model, Effect Msg )
loadUrl url model =
    case App.Route.parse url of
        Nothing ->
            ( { model | urlNotFound = True }, Effect.none )

        Just { isRedirect, route } ->
            if isRedirect then
                ( model, Effect.Nav.replaceUrl (App.Route.toString route) )

            else
                case App.Page.Id.fromRoute route of
                    Nothing ->
                        ( { model | urlNotFound = True }
                        , Effect.none
                        )

                    Just pageId ->
                        ( { model | urlNotFound = False }
                        , Effect.batch
                            [ Effect.Page.loadAt App.View.Region.Primary pageId
                            , Effect.Scroll.resetWindow
                            ]
                        )


toSub : App.Stores.Stores -> App.SubOptions Msg -> Model -> Listen.Listen (App.Msg Msg) -> Sub (App.Msg Msg)
toSub stores options model sub =
    Listen.toSubscription options sub


toCmd : App.Stores.Stores -> App.CmdOptions Msg -> Model -> Effect.Effect (App.Msg Msg) -> ( Model, Cmd (App.Msg Msg) )
toCmd stores options model effect =
    case effect of
        Effect.Batch effects ->
            let
                step nextEffect ( currentModel, commands ) =
                    let
                        ( nextModel, command ) =
                            toCmd stores options currentModel nextEffect
                    in
                    ( nextModel, command :: commands )

                ( finalModel, reversedCommands ) =
                    List.foldl step ( model, [] ) effects
            in
            ( finalModel, Cmd.batch (List.reverse reversedCommands) )

        _ ->
            ( model, Effect.toCmd options httpTarget effect )


httpTarget : Effect.UrlBase -> { headers : List Effect.Header, urlBase : String }
httpTarget urlBase =
    case urlBase of
        Effect.UrlApi ->
            { headers = []
            , urlBase = ""
            }

        Effect.UrlStaticFile ->
            { headers = []
            , urlBase = ""
            }

        Effect.UrlCustom base ->
            { headers = []
            , urlBase = base
            }



-- test : String
-- test =
--     True
