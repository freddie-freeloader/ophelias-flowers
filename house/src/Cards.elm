module Cards exposing (gift, pansies, rosemaries)

{-| The cream sheets that open over the room.
-}

import Art
import Flowers.Button as Button
import Flowers.Choice as Choice
import Flowers.Field as Field
import Flowers.LetterCard as LetterCard
import Flowers.WaxSeal as WaxSeal
import Html exposing (Html, button, div, h2, p, span, text)
import Html.Attributes exposing (attribute, class, id, placeholder, readonly, rows, type_, value)
import Html.Events exposing (onClick, onInput)
import Types exposing (Gift(..), PansyPage(..), Sky(..))


pansies :
    { sky : Sky
    , page : PansyPage
    , note : String
    , sealed : Bool
    , onSky : Sky -> msg
    , onWrite : msg
    , onBack : msg
    , onNote : String -> msg
    , onSeal : msg
    , onUnseal : msg
    , onClose : msg
    }
    -> Html msg
pansies config =
    shell
        { modifier = "sheet-pansy"
        , title = "Ophelia's Pansies"
        , icon = Art.pansyIcon 64
        , onClose = config.onClose
        }
        (case config.page of
            SkyPage ->
                [ p [ class "kicker" ] [ text "Today's sky" ]
                , div [ class "sky", attribute "role" "group", attribute "aria-label" "Today's sky" ]
                    [ skyButton config.sky Sunny "Sunny" (Art.sunIcon 48) config.onSky
                    , skyButton config.sky Cloudy "Cloudy" (Art.cloudIcon 48) config.onSky
                    , skyButton config.sky Rainy "Rainy" (Art.rainIcon 48) config.onSky
                    ]
                , div [ class "write" ]
                    [ Button.view Button.Primary
                        [ onClick config.onWrite ]
                        [ Art.featherIcon 16, text "Write a letter" ]
                    ]
                ]

            LetterPage ->
                [ div [ class "back-row" ]
                    [ Button.view Button.Ghost [ onClick config.onBack ] [ text "Today's sky" ] ]
                , p [ class "note" ] [ text "For a future you, whenever you want it." ]
                , letter
                    { label = "A note for a future you"
                    , placeholder = "The light today, and whatever you want to remember."
                    , note = config.note
                    , sealed = config.sealed
                    , seal = "Keep this note"
                    , kept = "Kept here, for a future you."
                    , onNote = config.onNote
                    , onSeal = config.onSeal
                    , onUnseal = config.onUnseal
                    }
                ]
        )


rosemaries :
    { name : String
    , note : String
    , sealed : Bool
    , onName : String -> msg
    , onNote : String -> msg
    , onSeal : msg
    , onUnseal : msg
    , onClose : msg
    }
    -> Html msg
rosemaries config =
    shell
        { modifier = "sheet-rosemary"
        , title = "Ophelia's Rosemaries"
        , icon = Art.rosemaryIcon 64
        , onClose = config.onClose
        }
        [ p [ class "note" ] [ text "For someone you love. You can leave it on a visit." ]
        , Field.input
            [ type_ "text"
            , placeholder "Their name, if you want it"
            , value config.name
            , onInput config.onName
            , attribute "autocomplete" "off"
            , attribute "aria-label" "Their name"
            , readonly config.sealed
            ]
        , letter
            { label = "A letter to someone you love"
            , placeholder = "A few words are enough."
            , note = config.note
            , sealed = config.sealed
            , seal = "Seal this letter"
            , kept = "Sealed. Nothing is sent."
            , onNote = config.onNote
            , onSeal = config.onSeal
            , onUnseal = config.onUnseal
            }
        ]


gift :
    { gift : Gift
    , note : String
    , onLeave : Gift -> msg
    , onTake : msg
    , onClose : msg
    }
    -> Html msg
gift config =
    shell
        { modifier = "sheet-dear"
        , title = "For someone dear"
        , icon = Art.houseIcon 64
        , onClose = config.onClose
        }
        [ p [ class "note" ] [ text "Leave a letter or a flower on the table. Press it again to take it back." ]
        , div [ class "choices" ]
            [ Choice.view
                { label = "Sealed letter"
                , pressed = config.gift == SealedLetter
                , onPress =
                    if config.gift == SealedLetter then
                        config.onTake

                    else
                        config.onLeave SealedLetter
                }
            , Choice.view
                { label = "A pansy"
                , pressed = config.gift == PansyBloom
                , onPress =
                    if config.gift == PansyBloom then
                        config.onTake

                    else
                        config.onLeave PansyBloom
                }
            , Choice.view
                { label = "A sprig of rosemary"
                , pressed = config.gift == RosemarySprig
                , onPress =
                    if config.gift == RosemarySprig then
                        config.onTake

                    else
                        config.onLeave RosemarySprig
                }
            ]
        , if config.note == "" then
            text ""

          else
            p [ class "note" ] [ text config.note ]
        ]


letter :
    { label : String
    , placeholder : String
    , note : String
    , sealed : Bool
    , seal : String
    , kept : String
    , onNote : String -> msg
    , onSeal : msg
    , onUnseal : msg
    }
    -> Html msg
letter config =
    let
        area =
            Field.area
                [ placeholder config.placeholder
                , value config.note
                , onInput config.onNote
                , rows 6
                , attribute "aria-label" config.label
                , readonly config.sealed
                ]
    in
    if config.sealed then
        div []
            [ LetterCard.view []
                [ area
                , p [ class "note" ] [ text config.kept ]
                ]
            , div [ class "back-row" ]
                [ Button.view Button.Ghost [ onClick config.onUnseal ] [ text "Open it again" ] ]
            ]

    else
        div []
            [ area
            , div [ class "seal-row" ]
                [ WaxSeal.button [ onClick config.onSeal ] (span [ class "seal-mark" ] [ text "♡" ]) config.seal ]
            ]


shell : { modifier : String, title : String, icon : Html msg, onClose : msg } -> List (Html msg) -> Html msg
shell config body =
    div
        [ class ("sheet " ++ config.modifier)
        , attribute "role" "dialog"
        , attribute "aria-modal" "true"
        , attribute "aria-labelledby" "sheet-title"
        ]
        (button
            [ type_ "button"
            , id "sheet-close"
            , class "sheet-close"
            , attribute "aria-label" "Close"
            , onClick config.onClose
            ]
            [ text "×" ]
            :: div [ class "sheet-icon" ] [ config.icon ]
            :: h2 [ id "sheet-title" ] [ text config.title ]
            :: ornament
            :: body
        )


ornament : Html msg
ornament =
    div [ class "ornament", attribute "aria-hidden" "true" ]
        [ span [] []
        , text "◆"
        , span [] []
        ]


skyButton : Sky -> Sky -> String -> Html msg -> (Sky -> msg) -> Html msg
skyButton current sky label icon onSky =
    button
        [ type_ "button"
        , class "sky-btn"
        , attribute "aria-pressed"
            (if current == sky then
                "true"

             else
                "false"
            )
        , onClick (onSky sky)
        ]
        [ icon
        , span [ class "sky-name" ] [ text label ]
        ]
