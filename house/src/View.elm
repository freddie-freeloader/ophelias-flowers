module View exposing (root, title)

{-| The room, the pills, and the sheet.
-}

import Art
import Cards
import Geom
import Html exposing (Html, button, div, h1, p, span, text)
import Html.Attributes exposing (attribute, autofocus, class, classList, id, style, tabindex, type_)
import Html.Events exposing (on, preventDefaultOn)
import Html.Lazy
import Json.Decode as Decode
import Model exposing (Model)
import Rooms
import Svg
import Svg.Attributes as A
import Types exposing (Card(..), PansyPage(..), Place(..), Sky(..))
import Update exposing (Msg(..))


title : Model -> String
title model =
    case model.place of
        Home ->
            "My house · Ophelia's Flowers"

        DearHouse ->
            "Visiting · Ophelia's Flowers"


root : Model -> Html Msg
root model =
    let
        px =
            Geom.pixelSize model.width model.height Rooms.width Rooms.height
    in
    div
        [ id "game-root"
        , classList
            [ ( "stage", True )
            , ( "stage-home", model.place == Home )
            , ( "stage-dear", model.place == DearHouse )
            ]
        , tabindex 0
        , autofocus True
        , attribute "aria-label" "Ophelia's cottage. Arrow keys or W A S D to walk, or tap the floor. Enter looks at a nearby flower. Escape closes."
        , preventDefaultOn "keydown" keyDown
        , on "keyup" keyUp
        ]
        [ h1 [ class "sr-only" ] [ text (heading model) ]
        , div
            [ class "play"
            , style "width" (pxSize (Rooms.width * px))
            , style "height" (pxSize (Rooms.height * px))
            ]
            [ room model px
            , div [ class "tags" ] (tags model px)
            , div [ class "touch", preventDefaultOn "pointerdown" pointer ] []
            ]
        , pills model
        , hint model
        , if model.card == NoCard then
            pad

          else
            text ""
        , sheet model
        ]


heading : Model -> String
heading model =
    case model.place of
        Home ->
            "Ophelia's house"

        DearHouse ->
            "A loved one's house"


room : Model -> Int -> Html Msg
room model px =
    Svg.svg
        [ A.viewBox ("0 0 " ++ String.fromInt Rooms.width ++ " " ++ String.fromInt Rooms.height)
        , A.width (String.fromInt (Rooms.width * px))
        , A.height (String.fromInt (Rooms.height * px))
        , A.class "room"
        , attribute "shape-rendering" "crispEdges"
        ]
        [ Html.Lazy.lazy3 Art.static model.place model.sky model.gift
        , Art.actor
            { x = model.x
            , y = model.y
            , facing = model.facing
            , frame =
                if model.stepping && not model.reducedMotion then
                    modBy 2 (floor (model.now / 160))

                else
                    0
            , marker = model.marker
            , rain = model.place == Home && model.sky == Rainy && not model.reducedMotion
            , phase = modBy 46 (floor (model.now / 48))
            }
        ]


tags : Model -> Int -> List (Html Msg)
tags model px =
    Rooms.for model.place
        |> .spots
        |> List.filter (showTag model)
        |> List.map (tag px)


showTag : Model -> Rooms.Spot -> Bool
showTag model spot =
    spot.alwaysLabel
        || (model.card == NoCard && Geom.distance (Geom.body model.x model.y) spot.approach <= spot.reach)


tag : Int -> Rooms.Spot -> Html Msg
tag px spot =
    div
        [ class "tag"
        , style "left" (String.fromFloat (spot.labelAt.x * toFloat px) ++ "px")
        , style "top" (String.fromFloat (spot.labelAt.y * toFloat px) ++ "px")
        ]
        [ text spot.label ]


pills : Model -> Html Msg
pills model =
    div [ class "pills" ]
        [ button
            [ type_ "button"
            , class "pill"
            , attribute "aria-pressed" (bool (model.place == Home))
            , Html.Events.onClick GoHome
            ]
            [ Art.pansyIcon 16, text "My House" ]
        , button
            [ type_ "button"
            , class "pill"
            , attribute "aria-pressed" (bool (model.place == DearHouse))
            , Html.Events.onClick GoVisit
            ]
            [ Art.houseIcon 16, text "Visit" ]
        ]


hint : Model -> Html Msg
hint model =
    if model.hintSeen || model.card /= NoCard then
        text ""

    else
        p [ class "hint" ] [ text "Tap the floor to walk. Tap a flower, or press Enter beside it." ]


pad : Html Msg
pad =
    div [ class "pad" ]
        [ padButton "up" "pad-up" "Walk up"
        , padButton "left" "pad-left" "Walk left"
        , padButton "right" "pad-right" "Walk right"
        , padButton "down" "pad-down" "Walk down"
        ]


padButton : String -> String -> String -> Html Msg
padButton dir place label =
    button
        [ type_ "button"
        , class ("pad-btn " ++ place)
        , attribute "aria-label" label
        , preventDefaultOn "pointerdown" (Decode.succeed ( TouchChanged True dir, True ))
        , on "pointerup" (Decode.succeed (TouchChanged False dir))
        , on "pointerleave" (Decode.succeed (TouchChanged False dir))
        , on "pointercancel" (Decode.succeed (TouchChanged False dir))
        ]
        [ span [ class ("arrow arrow-" ++ dir) ] [] ]


sheet : Model -> Html Msg
sheet model =
    case model.card of
        NoCard ->
            text ""

        PansyCard page ->
            Cards.pansies
                { sky = model.sky
                , page = page
                , note = model.pansyNote
                , sealed = model.pansySealed
                , onSky = ChooseSky
                , onWrite = OpenPansyLetter
                , onBack = ClosePansyLetter
                , onNote = PansyNote
                , onSeal = SealPansy
                , onUnseal = UnsealPansy
                , onClose = CloseCard
                }

        RosemaryCard ->
            Cards.rosemaries
                { name = model.dearName
                , note = model.dearNote
                , sealed = model.dearSealed
                , onName = DearName
                , onNote = DearNote
                , onSeal = SealDear
                , onUnseal = UnsealDear
                , onClose = CloseCard
                }

        GiftCard ->
            Cards.gift
                { gift = model.gift
                , note = model.giftNote
                , onLeave = LeaveGift
                , onTake = TakeGift
                , onClose = CloseCard
                }


pointer : Decode.Decoder ( Msg, Bool )
pointer =
    Decode.map2 (\x y -> ( Pointed x y, True ))
        (Decode.field "clientX" Decode.float)
        (Decode.field "clientY" Decode.float)


keyDown : Decode.Decoder ( Msg, Bool )
keyDown =
    Decode.map2
        (\key tagName ->
            let
                typing =
                    tagName == "INPUT" || tagName == "TEXTAREA" || tagName == "BUTTON" || tagName == "A"

                moving =
                    isMove key

                act =
                    key == " " || key == "Spacebar" || key == "Enter"
            in
            ( KeyChanged True key typing, (moving || act) && not typing )
        )
        (Decode.field "key" Decode.string)
        targetTag


keyUp : Decode.Decoder Msg
keyUp =
    Decode.map (\key -> KeyChanged False key False) (Decode.field "key" Decode.string)


targetTag : Decode.Decoder String
targetTag =
    Decode.oneOf
        [ Decode.at [ "target", "tagName" ] Decode.string
        , Decode.succeed ""
        ]


isMove : String -> Bool
isMove key =
    case key of
        "ArrowUp" ->
            True

        "ArrowDown" ->
            True

        "ArrowLeft" ->
            True

        "ArrowRight" ->
            True

        "w" ->
            True

        "a" ->
            True

        "s" ->
            True

        "d" ->
            True

        "W" ->
            True

        "A" ->
            True

        "S" ->
            True

        "D" ->
            True

        _ ->
            False


bool : Bool -> String
bool value =
    if value then
        "true"

    else
        "false"


pxSize : Int -> String
pxSize n =
    String.fromInt n ++ "px"
