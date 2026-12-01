module Store.Test exposing (Model, Msg(..), store)

import App.Store
import Effect
import Listen


type alias Model =
    Int


type Msg
    = Tick


store =
    App.Store.store
        { init = \_ _ _ -> ( 0, Effect.none )
        , update = \_ model -> ( model + 1, Effect.CancelHttp "store-update" )
        , subscriptions = \_ -> Listen.none
        }
