module RoomsTest exposing (suite)

import Expect
import Geom
import Rooms
import Test exposing (Test, describe, test)
import Types exposing (Place(..), SpotId(..))


suite : Test
suite =
    describe "cottages"
        [ test "home spawn, approaches, and paths stay on the floor" <|
            \_ ->
                walkable Home
        , test "visit spawn, approach, and path stay on the floor" <|
            \_ ->
                walkable DearHouse
        , test "flowers answer a tap on the plant" <|
            \_ ->
                let
                    room =
                        Rooms.for Home

                    pansy =
                        find Pansies room
                in
                Rooms.spotAt (pansy.hit.x + 2) (pansy.hit.y + 2) room
                    |> Maybe.map .id
                    |> Expect.equal (Just Pansies)
        , test "the open floor is not a flower" <|
            \_ ->
                let
                    room =
                        Rooms.for Home
                in
                Rooms.spotAt room.spawn.x room.spawn.y room
                    |> Expect.equal Nothing
        , test "standing at a plant's approach can speak to it" <|
            \_ ->
                let
                    room =
                        Rooms.for Home

                    rosemary =
                        find Rosemaries room
                in
                Rooms.nearest rosemary.approach.x rosemary.approach.y room
                    |> Maybe.map .id
                    |> Expect.equal (Just Rosemaries)
        ]


walkable : Place -> Expect.Expectation
walkable place =
    let
        room =
            Rooms.for place

        clear here =
            not (List.any (Geom.overlaps (Geom.foot here)) room.solids)
    in
    Expect.all
        [ \_ -> clear room.spawn |> Expect.equal True
        , \_ ->
            List.all (\spot -> clear spot.approach) room.spots
                |> Expect.equal True
        , \_ ->
            List.all (reaches room) room.spots
                |> Expect.equal True
        ]
        ()


reaches : Rooms.Room -> Rooms.Spot -> Bool
reaches room spot =
    let
        path =
            Geom.route Rooms.grid room.solids room.spawn spot.approach

        clear here =
            not (List.any (Geom.overlaps (Geom.foot here)) room.solids)

        mids =
            List.map2 (\a b -> { x = (a.x + b.x) / 2, y = (a.y + b.y) / 2 }) (room.spawn :: path) path
    in
    (path /= []) && List.all clear path && List.all clear mids


find : SpotId -> Rooms.Room -> Rooms.Spot
find id room =
    room.spots
        |> List.filter (\spot -> spot.id == id)
        |> List.head
        |> Maybe.withDefault
            { id = id
            , hit = Geom.box 0 0 0 0
            , approach = Geom.body 0 0
            , reach = 0
            , label = ""
            , labelAt = Geom.body 0 0
            , focus = Geom.body 0 0
            , alwaysLabel = False
            }
