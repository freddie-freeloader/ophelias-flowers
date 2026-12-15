module Rooms exposing
    ( At
    , DearLayout
    , Decor(..)
    , HomeLayout
    , IBox
    , Room
    , Spot
    , at
    , for
    , grid
    , height
    , ib
    , nearest
    , spotAt
    , width
    )

{-| Two cottages: Ophelia's, and a loved one's.
Solids and pictures share the same coordinates.
-}

import Geom exposing (Body, Box, Grid)
import Types exposing (Place(..), SpotId(..))


width : Int
width =
    120


height : Int
height =
    88


grid : Grid
grid =
    { width = toFloat width
    , height = toFloat height
    , cell = 4
    }


type alias IBox =
    { x : Int
    , y : Int
    , w : Int
    , h : Int
    }


type alias At =
    { x : Int
    , y : Int
    }


ib : Int -> Int -> Int -> Int -> IBox
ib x y w h =
    { x = x, y = y, w = w, h = h }


at : Int -> Int -> At
at x y =
    { x = x, y = y }


type alias HomeLayout =
    { window : IBox
    , shelf : IBox
    , picture : IBox
    , chair : IBox
    , table : IBox
    , rug : IBox
    , door : IBox
    , basket : IBox
    , side : IBox
    , peg : At
    , hang : At
    , wallShelf : IBox
    , pansy : At
    , rosemary : At
    }


type alias DearLayout =
    { window : IBox
    , picture : IBox
    , bench : IBox
    , table : IBox
    , rug : IBox
    , door : IBox
    , crate : IBox
    , vase : At
    , giftAt : At
    }


type Decor
    = HomeDecor HomeLayout
    | DearDecor DearLayout


type alias Spot =
    { id : SpotId
    , hit : Box
    , approach : Body
    , reach : Float
    , label : String
    , labelAt : Body
    , focus : Body
    , alwaysLabel : Bool
    }


type alias Room =
    { place : Place
    , spawn : Body
    , facingIn : Types.Facing
    , solids : List Box
    , spots : List Spot
    , decor : Decor
    }


for : Place -> Room
for place =
    case place of
        Home ->
            home

        DearHouse ->
            dear


spotAt : Float -> Float -> Room -> Maybe Spot
spotAt x y room =
    room.spots
        |> List.filter (\spot -> Geom.contains spot.hit x y)
        |> List.head


nearest : Float -> Float -> Room -> Maybe Spot
nearest x y room =
    let
        here =
            Geom.body x y
    in
    room.spots
        |> List.filter (\spot -> Geom.distance here spot.approach <= spot.reach)
        |> List.sortBy (\spot -> Geom.distance here spot.approach)
        |> List.head


home : Room
home =
    let
        layout =
            homeLayout
    in
    { place = Home
    , spawn = Geom.body 76 64
    , facingIn = Types.Left
    , solids = bounds ++ homeSolids layout
    , spots = homeSpots layout
    , decor = HomeDecor layout
    }


dear : Room
dear =
    let
        layout =
            dearLayout
    in
    { place = DearHouse
    , spawn = Geom.body 78 72
    , facingIn = Types.Up
    , solids = bounds ++ dearSolids layout
    , spots = dearSpots layout
    , decor = DearDecor layout
    }


homeLayout : HomeLayout
homeLayout =
    { window = ib 42 4 38 22
    , shelf = ib 4 8 22 28
    , picture = ib 30 6 11 10
    , chair = ib 90 34 26 24
    , table = ib 30 46 34 14
    , rug = ib 20 50 60 24
    , door = ib 48 74 24 14
    , basket = ib 4 56 14 12
    , side = ib 104 60 12 8
    , peg = at 114 16
    , hang = at 1 0
    , wallShelf = ib 98 6 18 4
    , pansy = at 36 38
    , rosemary = at 56 8
    }


dearLayout : DearLayout
dearLayout =
    { window = ib 6 4 34 22
    , picture = ib 52 6 16 12
    , bench = ib 90 36 24 18
    , table = ib 44 46 30 14
    , rug = ib 28 40 64 34
    , door = ib 48 74 24 14
    , crate = ib 96 58 18 14
    , vase = at 16 12
    , giftAt = at 52 44
    }


bounds : List Box
bounds =
    [ fbox (ib 0 0 120 36)
    , fbox (ib 0 0 3 88)
    , fbox (ib 117 0 3 88)
    , fbox (ib 0 84 120 4)
    ]


homeSolids : HomeLayout -> List Box
homeSolids layout =
    [ fbox (ib (layout.shelf.x + 1) 30 18 12)
    , fbox (ib (layout.chair.x + 2) 46 22 12)
    , fbox (ib (layout.table.x + 2) 52 30 14)
    , fbox (ib (layout.basket.x + 1) 62 12 8)
    , fbox (ib (layout.side.x + 1) 64 10 8)
    ]


dearSolids : DearLayout -> List Box
dearSolids layout =
    [ fbox (ib (layout.bench.x + 2) 46 20 10)
    , fbox (ib (layout.table.x + 2) 52 26 14)
    , fbox (ib (layout.crate.x + 1) 64 16 8)
    ]


homeSpots : HomeLayout -> List Spot
homeSpots layout =
    [ { id = Pansies
      , hit = fbox (ib (layout.pansy.x - 2) (layout.pansy.y - 2) 22 22)
      , approach = Geom.body (toFloat layout.table.x + 16) 68
      , reach = 18
      , label = "Pansies"
      , labelAt = Geom.body (toFloat layout.pansy.x + 8) (toFloat layout.pansy.y - 1)
      , focus = Geom.body (toFloat layout.pansy.x + 8) (toFloat layout.pansy.y + 8)
      , alwaysLabel = True
      }
    , { id = Rosemaries
      , hit = fbox (ib (layout.rosemary.x - 2) (layout.rosemary.y - 1) 16 18)
      , approach = Geom.body (toFloat layout.rosemary.x + 6) 42
      , reach = 16
      , label = "Rosemary"
      , labelAt = Geom.body (toFloat layout.rosemary.x + 6) (toFloat layout.rosemary.y - 1)
      , focus = Geom.body (toFloat layout.rosemary.x + 6) (toFloat layout.rosemary.y + 8)
      , alwaysLabel = True
      }
    ]


dearSpots : DearLayout -> List Spot
dearSpots layout =
    [ { id = GiftTable
      , hit = fbox (ib layout.table.x (layout.table.y - 2) layout.table.w 16)
      , approach = Geom.body (toFloat layout.table.x + 15) 68
      , reach = 18
      , label = "Leave something"
      , labelAt = Geom.body (toFloat layout.table.x + 15) (toFloat layout.table.y - 2)
      , focus = Geom.body (toFloat layout.table.x + 15) (toFloat layout.table.y + 6)
      , alwaysLabel = False
      }
    ]


fbox : IBox -> Box
fbox item =
    { x = toFloat item.x
    , y = toFloat item.y
    , w = toFloat item.w
    , h = toFloat item.h
    }
