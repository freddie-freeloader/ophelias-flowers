module Main exposing (main)

{-| The playable cottage. Shared Flowers modules stay in ../src.
-}

import Browser
import Model exposing (Model)
import Update exposing (Msg)
import View


main : Program Update.Flags Model Msg
main =
    Browser.document
        { init = Update.init
        , view =
            \model ->
                { title = View.title model
                , body = [ View.root model ]
                }
        , update = Update.update
        , subscriptions = Update.subscriptions
        }
