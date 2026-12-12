module Model exposing (Model)

{-| Everything the cottage remembers. It all stays in the page.
-}

import Geom exposing (Body)
import Set
import Types exposing (Card(..), Facing(..), Gift(..), Place(..), Sky(..))


type alias Model =
    { place : Place
    , x : Float
    , y : Float
    , facing : Facing
    , stepping : Bool
    , keys : Set.Set String
    , touch : Set.Set String
    , route : List Body
    , marker : Maybe Body
    , card : Card
    , sky : Sky
    , pansyNote : String
    , pansySealed : Bool
    , dearName : String
    , dearNote : String
    , dearSealed : Bool
    , gift : Gift
    , giftNote : String
    , width : Float
    , height : Float
    , reducedMotion : Bool
    , now : Float
    , hintSeen : Bool
    }
