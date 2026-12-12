module GeomTest exposing (suite)

import Expect
import Geom exposing (body, box)
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "movement"
        [ test "a step into a solid is refused" <|
            \_ ->
                Geom.slide [ box 16 0 20 40 ] 6 0 (body 10 16)
                    |> Expect.equal (body 10 16)
        , test "a clear step is kept" <|
            \_ ->
                Geom.slide [ box 16 0 20 40 ] 1 0 (body 10 16)
                    |> Expect.equal (body 11 16)
        , test "a blocked axis still slides along the free one" <|
            \_ ->
                Geom.slide [ box 16 0 20 40 ] 6 4 (body 10 16)
                    |> Expect.equal (body 10 20)
        , test "diagonal steps are not faster than straight ones" <|
            \_ ->
                let
                    moved =
                        Geom.move [] 10 { dx = 1, dy = 1, target = Nothing } (body 0 0)
                in
                Expect.within (Expect.Absolute 0.01) 10 (Geom.distance (body 0 0) moved.body)
        , test "a short route is empty inside one cell" <|
            \_ ->
                Geom.route grid [] (body 10 10) (body 11 11)
                    |> Expect.equal []
        , test "a route walks around a wall" <|
            \_ ->
                let
                    wall =
                        box 28 0 12 36

                    path =
                        Geom.route grid [ wall ] (body 12 16) (body 56 16)
                in
                Expect.all
                    [ \_ -> List.length path |> Expect.greaterThan 0
                    , \_ -> List.all (free [ wall ]) path |> Expect.equal True
                    , \_ ->
                        List.any (\point -> point.y > 36 && point.x > 28 && point.x < 40) path
                            |> Expect.equal True
                    ]
                    ()
        , test "pixel size fits the viewport on whole pixels" <|
            \_ ->
                Expect.all
                    [ \_ -> Geom.pixelSize 1280 800 120 88 |> Expect.equal 9
                    , \_ -> Geom.pixelSize 390 844 120 88 |> Expect.equal 3
                    , \_ -> Geom.pixelSize 200 200 120 88 |> Expect.equal 2
                    , \_ -> Geom.pixelSize 1920 1080 120 88 |> Expect.equal 12
                    , \_ -> Geom.pixelSize 4000 2200 120 88 |> Expect.equal 12
                    ]
                    ()
        ]


grid : Geom.Grid
grid =
    { width = 80, height = 64, cell = 4 }


free : List Geom.Box -> Geom.Body -> Bool
free solids here =
    not (List.any (Geom.overlaps (Geom.foot here)) solids)
