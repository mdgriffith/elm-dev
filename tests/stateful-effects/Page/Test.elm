module Page.Test exposing (Model, Msg(..), page)

import App.Page
import Effect
import Html
import Listen


type alias Model =
    Int


type Msg
    = Tick


page =
    App.Page.page
        { init = \_ _ _ _ -> App.Page.initWith 0 (Effect.CancelHttp "page-init")
        , update = \_ _ model -> ( model + 1, Effect.CancelHttp "page-update" )
        , subscriptions = \_ _ -> Listen.onBroadcast (\_ -> Just Tick)
        , view = \_ _ _ -> { title = "test", body = Html.text "test" }
        }
