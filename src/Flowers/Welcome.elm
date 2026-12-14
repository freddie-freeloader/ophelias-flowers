module Flowers.Welcome exposing (Content, view, viewWith)

{-| A first visit. The app brings its own mark, words, and button.

@docs Content, view, viewWith

-}

import Flowers.Button as Button
import Html exposing (Html, details, div, h1, p, summary, text)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)


{-| What the welcome shows. An empty `story` hides the quiet disclosure.
-}
type alias Content msg =
    { title : String
    , mark : Html msg
    , ledes : List String
    , storyTitle : String
    , story : List String
    , beginLabel : String
    , onBegin : msg
    }


{-| The mark, the short lines, the button, then the story if there is one.
-}
view : Content msg -> Html msg
view content =
    viewWith [] content


{-| The same welcome, with extra content just before the begin button.

A name field belongs here. `view` is this with nothing extra.

-}
viewWith : List (Html msg) -> Content msg -> Html msg
viewWith extra content =
    div [ class "welcome" ]
        (content.mark
            :: h1 [] [ text content.title ]
            :: List.map lede content.ledes
            ++ beforeBegin extra
            ++ [ div [ class "actions" ]
                    [ Button.view Button.Primary
                        [ onClick content.onBegin ]
                        [ text content.beginLabel ]
                    ]
               , story content
               ]
        )


beforeBegin : List (Html msg) -> List (Html msg)
beforeBegin extra =
    case extra of
        [] ->
            []

        nodes ->
            [ div [ class "welcome-extra" ] nodes ]


lede : String -> Html msg
lede line =
    p [ class "lede" ] [ text line ]


story : Content msg -> Html msg
story content =
    case content.story of
        [] ->
            text ""

        paragraphs ->
            details [ class "welcome-story" ]
                (summary [] [ text content.storyTitle ]
                    :: List.map storyLine paragraphs
                )


storyLine : String -> Html msg
storyLine line =
    p [] [ text line ]
