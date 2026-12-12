module Art exposing
    ( actor
    , cloudIcon
    , featherIcon
    , houseIcon
    , pansyIcon
    , rainIcon
    , rosemaryIcon
    , static
    , sunIcon
    )

{-| Chunky pixel pictures for the cottage and the cards.
Every shape sits on the same whole-pixel grid.
-}

import Geom exposing (Body)
import Html.Attributes exposing (attribute)
import Rooms exposing (DearLayout, Decor(..), HomeLayout, IBox)
import Svg exposing (Svg, g, rect, svg)
import Svg.Attributes as A
import Types exposing (Facing(..), Gift(..), Place(..), Sky(..))


type alias Pix =
    { x : Int
    , y : Int
    , w : Int
    , h : Int
    , fill : String
    , twinkle : Bool
    }


type alias Glyph =
    { width : Int
    , height : Int
    , pixels : List Pix
    }


type alias Theme =
    { wallTop : String
    , wall : String
    , base : String
    , woodA : String
    , woodB : String
    , woodC : String
    , woodD : String
    , seam : String
    , sun : String
    , sunDeep : String
    , rug : String
    , rugCream : String
    , rugMotif : String
    , fringe : String
    , chair : String
    , chairDark : String
    , chairLight : String
    , throwA : String
    , throwB : String
    , pot : String
    , potDark : String
    , leaf : String
    , leafDark : String
    , frame : String
    , glass : String
    , glassHi : String
    , curtain : String
    , curtainFold : String
    , sill : String
    }


type Light
    = NoLight
    | CenterLight
    | LeftLight


type Pane
    = Day
    | Cloud
    | Rain


block : Int -> Int -> Int -> Int -> String -> Pix
block x y w h fill =
    { x = x, y = y, w = w, h = h, fill = fill, twinkle = False }


spark : Int -> Int -> String -> Pix
spark x y fill =
    { x = x, y = y, w = 1, h = 1, fill = fill, twinkle = True }


shift : Int -> Int -> List Pix -> List Pix
shift dx dy pixels =
    List.map (\p -> { p | x = p.x + dx, y = p.y + dy }) pixels


zoom : Int -> List Pix -> List Pix
zoom n pixels =
    List.map (\p -> { p | x = p.x * n, y = p.y * n, w = p.w * n, h = p.h * n }) pixels


mirror : Int -> Pix -> Pix
mirror center p =
    { p | x = center * 2 - (p.x + p.w) }


draw : List Pix -> List (Svg msg)
draw pixels =
    List.map one pixels


one : Pix -> Svg msg
one p =
    let
        base =
            [ A.x (String.fromInt p.x)
            , A.y (String.fromInt p.y)
            , A.width (String.fromInt p.w)
            , A.height (String.fromInt p.h)
            , A.fill p.fill
            ]
    in
    rect
        (if p.twinkle then
            A.class "sparkle"
                :: Html.Attributes.style "animation-delay" (String.fromInt (modBy 5 (p.x + p.y * 2)) ++ "00ms")
                :: base

         else
            base
        )
        []


static : Place -> Sky -> Gift -> Svg msg
static place sky gift =
    g [ attribute "shape-rendering" "crispEdges" ]
        (draw (still place sky gift))


actor :
    { x : Float
    , y : Float
    , facing : Facing
    , frame : Int
    , marker : Maybe Body
    , rain : Bool
    , phase : Int
    }
    -> Svg msg
actor model =
    let
        fx =
            round model.x

        fy =
            round model.y
    in
    g []
        (draw (markerPixels model.marker)
            ++ draw (rainPixels model.rain model.phase)
            ++ draw (hero model.facing model.frame fx fy)
        )


markerPixels : Maybe Body -> List Pix
markerPixels mark =
    case mark of
        Nothing ->
            []

        Just point ->
            let
                x =
                    round point.x

                y =
                    round point.y
            in
            [ block (x - 2) y 5 1 "#fff3c4"
            , block x (y - 2) 1 5 "#fff3c4"
            , block (x - 1) (y - 1) 3 3 "#e2b84a"
            ]


rainPixels : Bool -> Int -> List Pix
rainPixels raining phase =
    if raining then
        List.range 0 14
            |> List.map
                (\i ->
                    let
                        x =
                            10 + modBy 100 (i * 19)

                        y =
                            36 + modBy 46 (i * 13 + phase)
                    in
                    block x y 1 2 "#7ea0c0"
                )

    else
        []


still : Place -> Sky -> Gift -> List Pix
still place sky gift =
    case Rooms.for place |> .decor of
        HomeDecor layout ->
            homePixels layout (pane Home sky) (light Home sky)

        DearDecor layout ->
            dearPixels layout gift


homePixels : HomeLayout -> Pane -> Light -> List Pix
homePixels layout paneKind lit =
    let
        theme =
            homeTheme
    in
    wall theme
        ++ window theme paneKind layout.window
        ++ landscape theme layout.picture
        ++ wallShelf theme layout.wallShelf
        ++ hanging layout.hang.x layout.hang.y
        ++ floor theme lit
        ++ glow lit
        ++ rug theme layout.rug
        ++ basket theme layout.basket
        ++ sideTable theme layout.side
        ++ chair theme layout.chair
        ++ bookcase theme layout.shelf
        ++ table theme layout.table
        ++ doily (layout.pansy.x + 3) (layout.pansy.y + 12)
        ++ shift layout.pansy.x layout.pansy.y pansyGlyph.pixels
        ++ shift layout.rosemary.x layout.rosemary.y rosemaryGlyph.pixels
        ++ sparkles layout.pansy.x layout.pansy.y
        ++ motes lit
        ++ peg layout.peg.x layout.peg.y
        ++ doormat theme layout.door
        ++ door theme layout.door


dearPixels : DearLayout -> Gift -> List Pix
dearPixels layout gift =
    let
        theme =
            dearTheme
    in
    wall theme
        ++ window theme Day layout.window
        ++ bloomPicture theme layout.picture
        ++ floor theme LeftLight
        ++ glow LeftLight
        ++ rug theme layout.rug
        ++ bench theme layout.bench
        ++ crate theme layout.crate
        ++ table theme layout.table
        ++ doily (layout.table.x + layout.table.w // 2 - 5) (layout.table.y + 3)
        ++ shift layout.vase.x layout.vase.y vaseGlyph.pixels
        ++ giftPixels gift layout.giftAt.x layout.giftAt.y
        ++ motes LeftLight
        ++ doormat theme layout.door
        ++ door theme layout.door


pane : Place -> Sky -> Pane
pane place sky =
    case ( place, sky ) of
        ( DearHouse, _ ) ->
            Day

        ( Home, Sunny ) ->
            Day

        ( Home, Cloudy ) ->
            Cloud

        ( Home, Rainy ) ->
            Rain


light : Place -> Sky -> Light
light place sky =
    case ( place, sky ) of
        ( Home, Sunny ) ->
            CenterLight

        ( DearHouse, _ ) ->
            LeftLight

        _ ->
            NoLight



-- Palette


homeTheme : Theme
homeTheme =
    { wallTop = "#f3e6cf"
    , wall = "#efe0c6"
    , base = "#d9c4a4"
    , woodA = "#e4b56a"
    , woodB = "#d9a45a"
    , woodC = "#c48c42"
    , woodD = "#8d5e2c"
    , seam = "#a87230"
    , sun = "#ffe7b0"
    , sunDeep = "#f6d48a"
    , rug = "#c5b0dc"
    , rugCream = "#f6f1e6"
    , rugMotif = "#ddcdee"
    , fringe = "#f3ecdf"
    , chair = "#8e6cb4"
    , chairDark = "#6e5094"
    , chairLight = "#b494d0"
    , throwA = "#d4c4e4"
    , throwB = "#f7f1e6"
    , pot = "#c4654a"
    , potDark = "#9a4a36"
    , leaf = "#5a9a52"
    , leafDark = "#3d7a48"
    , frame = "#c4a06a"
    , glass = "#9fd4f2"
    , glassHi = "#fff0b8"
    , curtain = "#f7f1e4"
    , curtainFold = "#e6d8c4"
    , sill = "#e8c888"
    }


dearTheme : Theme
dearTheme =
    { wallTop = "#f6e4d4"
    , wall = "#f3dcc8"
    , base = "#e4c4ae"
    , woodA = "#e2a878"
    , woodB = "#d49468"
    , woodC = "#c48458"
    , woodD = "#8d5340"
    , seam = "#b07050"
    , sun = "#f3c8a4"
    , sunDeep = "#e8b48c"
    , rug = "#b7cba4"
    , rugCream = "#f7f3e8"
    , rugMotif = "#d5e4c8"
    , fringe = "#f6f0e4"
    , chair = "#d49090"
    , chairDark = "#b86e70"
    , chairLight = "#f0c2bc"
    , throwA = "#f0d2c4"
    , throwB = "#f7f1e6"
    , pot = "#c47a5a"
    , potDark = "#9a5840"
    , leaf = "#6a9458"
    , leafDark = "#46683c"
    , frame = "#d0a878"
    , glass = "#f2c48a"
    , glassHi = "#fff0d0"
    , curtain = "#f8efe6"
    , curtainFold = "#ead8c8"
    , sill = "#e8b888"
    }



-- Room pieces


wall : Theme -> List Pix
wall theme =
    [ block 0 0 120 26 theme.wallTop
    , block 0 26 120 6 theme.wall
    , block 0 32 120 2 theme.base
    ]


glow : Light -> List Pix
glow lit =
    case lit of
        CenterLight ->
            [ block 44 34 40 6 "#ffe9b4"
            , block 36 40 56 8 "#f8d48a"
            ]

        LeftLight ->
            [ block 4 34 30 6 "#f8d0ae"
            , block 4 40 42 8 "#f0c49a"
            ]

        NoLight ->
            []


floor : Theme -> Light -> List Pix
floor theme lit =
    let
        bands =
            List.range 0 13
                |> List.concatMap
                    (\i ->
                        let
                            y =
                                34 + i * 4

                            base =
                                if modBy 2 i == 0 then
                                    theme.woodA

                                else
                                    theme.woodB

                            warm =
                                if modBy 2 i == 0 then
                                    theme.sun

                                else
                                    theme.sunDeep
                        in
                        [ block 0 y 120 3 base
                        , block 0 (y + 3) 120 1 theme.seam
                        ]
                            ++ shaft theme lit warm y i
                    )
    in
    bands ++ planks theme ++ knots theme


shaft : Theme -> Light -> String -> Int -> Int -> List Pix
shaft _ lit warm y i =
    case lit of
        NoLight ->
            []

        CenterLight ->
            let
                t =
                    toFloat i / 13

                left =
                    38 - round (t * 20)

                right =
                    86 + round (t * 24)
            in
            [ block left y (right - left) 3 warm ]

        LeftLight ->
            let
                t =
                    toFloat i / 13

                right =
                    20 + round (t * 68)
            in
            [ block 4 y (right - 4) 3 warm ]


planks : Theme -> List Pix
planks theme =
    [ block 22 34 1 54 theme.seam
    , block 58 50 1 38 theme.seam
    , block 86 34 1 26 theme.seam
    , block 104 60 1 28 theme.seam
    , block 40 68 1 20 theme.seam
    ]


knots : Theme -> List Pix
knots theme =
    [ block 18 44 2 2 theme.woodC
    , block 70 58 3 2 theme.woodD
    , block 96 42 2 2 theme.woodC
    , block 30 76 2 1 theme.woodD
    ]


window : Theme -> Pane -> IBox -> List Pix
window theme paneKind box =
    let
        x =
            box.x

        y =
            box.y

        w =
            box.w

        h =
            box.h

        colors =
            paneColors theme paneKind

        midX =
            x + w // 2

        midY =
            y + (h // 2) - 1
    in
    [ block (x - 5) (y - 1) 6 (h - 2) theme.curtain
    , block (x - 4) y 2 (h - 8) theme.curtainFold
    , block (x + w - 1) (y - 1) 6 (h - 2) theme.curtain
    , block (x + w) y 2 (h - 8) theme.curtainFold
    , block x y w h theme.frame
    , block (x + 2) (y + 2) (w - 4) (h - 7) colors.glass
    , block midX (y + 2) 1 (h - 7) theme.frame
    , block (x + 2) midY (w - 4) 1 theme.frame
    , block (x + 3) (y + 3) 4 2 colors.hi
    , block (midX + 3) (y + 3) 3 2 colors.hi
    , block (x - 2) (y + h - 4) (w + 4) 3 theme.sill
    , block (x - 2) (y + h - 1) (w + 4) 2 theme.woodD
    ]
        ++ sunDisk paneKind (x + w - 12) (y + 4)
        ++ rainSpecks paneKind (x + 6) (y + 5)


paneColors : Theme -> Pane -> { glass : String, hi : String }
paneColors theme paneKind =
    case paneKind of
        Day ->
            { glass = theme.glass, hi = theme.glassHi }

        Cloud ->
            { glass = "#d5dde4", hi = "#eef2f5" }

        Rain ->
            { glass = "#8ea4b8", hi = "#d7e4f0" }


sunDisk : Pane -> Int -> Int -> List Pix
sunDisk paneKind x y =
    case paneKind of
        Day ->
            [ block x y 5 5 "#ffe7a0"
            , block (x + 1) (y + 1) 3 3 "#fff6d0"
            ]

        _ ->
            []


rainSpecks : Pane -> Int -> Int -> List Pix
rainSpecks paneKind x y =
    case paneKind of
        Rain ->
            [ block x y 1 2 "#e7f2f8"
            , block (x + 8) (y + 4) 1 2 "#d5e6f2"
            , block (x + 16) (y + 1) 1 2 "#e7f2f8"
            , block (x + 22) (y + 6) 1 2 "#c5d8ea"
            ]

        _ ->
            []


rug : Theme -> IBox -> List Pix
rug theme box =
    let
        x =
            box.x

        y =
            box.y

        w =
            box.w

        h =
            box.h
    in
    [ block x (y - 2) w 2 theme.fringe
    , block (x + 2) (y - 3) (w - 4) 1 theme.fringe
    , block x y w h theme.rug
    , block (x + 3) (y + 3) (w - 6) (h - 6) theme.rugCream
    , block (x + 5) (y + 5) (w - 10) 1 theme.rugMotif
    , block (x + 5) (y + h - 6) (w - 10) 1 theme.rugMotif
    , block (x + 5) (y + 5) 1 (h - 10) theme.rugMotif
    , block (x + w - 6) (y + 5) 1 (h - 10) theme.rugMotif
    , block x (y + h) w 2 theme.fringe
    ]
        ++ diamond (x + w // 2 - 3) (y + h // 2 - 3) theme.rug


diamond : Int -> Int -> String -> List Pix
diamond x y color =
    [ block (x + 2) y 2 1 color
    , block (x + 1) (y + 1) 4 1 color
    , block x (y + 2) 6 2 color
    , block (x + 1) (y + 4) 4 1 color
    , block (x + 2) (y + 5) 2 1 color
    ]


landscape : Theme -> IBox -> List Pix
landscape theme box =
    [ block box.x box.y box.w box.h theme.frame
    , block (box.x + 1) (box.y + 1) (box.w - 2) (box.h - 2) "#9fd4ea"
    , block (box.x + 1) (box.y + 5) (box.w - 2) 4 "#7aaa62"
    , block (box.x + 2) (box.y + 6) 4 3 "#5a8a48"
    , block (box.x + box.w - 4) (box.y + 2) 2 2 "#fff4c8"
    ]


bloomPicture : Theme -> IBox -> List Pix
bloomPicture theme box =
    [ block box.x box.y box.w box.h theme.frame
    , block (box.x + 1) (box.y + 1) (box.w - 2) (box.h - 2) "#f6efe4"
    , block (box.x + 7) (box.y + 4) 2 5 theme.leafDark
    , block (box.x + 5) (box.y + 2) 3 3 "#e7a0b0"
    , block (box.x + 8) (box.y + 3) 3 2 "#f3c0c8"
    , block (box.x + 6) (box.y + 4) 2 2 "#f0c44a"
    ]


wallShelf : Theme -> IBox -> List Pix
wallShelf theme box =
    [ block box.x box.y box.w 3 theme.woodB
    , block box.x box.y box.w 1 theme.woodA
    , block (box.x + 2) (box.y + 3) 2 3 theme.woodD
    , block (box.x + box.w - 4) (box.y + 3) 2 3 theme.woodD
    , block (box.x + 3) (box.y - 3) 6 3 "#f7f1e6"
    , block (box.x + 4) (box.y - 2) 4 2 "#e7d8c8"
    , block (box.x + 11) (box.y - 4) 3 4 "#6a8f72"
    ]


hanging : Int -> Int -> List Pix
hanging x y =
    [ block (x + 4) y 1 4 "#6b4a30"
    , block x (y + 4) 9 5 "#3d7a48"
    , block (x + 1) (y + 5) 7 4 "#5a9a52"
    , block (x + 2) (y + 8) 2 3 "#3d7a48"
    , block (x + 5) (y + 8) 2 2 "#5a9a52"
    , block (x + 3) (y + 3) 3 2 "#c4654a"
    ]


bookcase : Theme -> IBox -> List Pix
bookcase theme box =
    let
        x =
            box.x

        y =
            box.y
    in
    [ block (x - 1) (y - 3) (box.w + 2) 3 theme.woodA
    , block (x - 1) (y - 3) (box.w + 2) 1 "#f0d7a0"
    , block x y box.w box.h theme.woodC
    , block (x + 1) (y + 1) (box.w - 2) (box.h - 2) "#5c3e28"
    , block (x + 1) (y + 9) (box.w - 2) 1 theme.woodA
    , block (x + 1) (y + 18) (box.w - 2) 1 theme.woodA
    , block (x + 2) (y - 8) 8 5 theme.leaf
    , block (x + 3) (y - 9) 5 3 theme.leafDark
    , block (x + 4) (y - 5) 4 2 theme.pot
    ]
        ++ bookRow (x + 2) (y + 2) False
        ++ bookRow (x + 2) (y + 11) True
        ++ bookRow (x + 2) (y + 20) False


bookRow : Int -> Int -> Bool -> List Pix
bookRow x y flip =
    let
        colors =
            if flip then
                [ "#d4a04a", "#2f5a40", "#f0ece4", "#8f4548", "#6a5088", "#e4d09a", "#c46b4a", "#3f6b4a" ]

            else
                [ "#3f6b4a", "#c46b4a", "#e4d09a", "#6a5088", "#8f4548", "#f0ece4", "#2f5a40", "#d4a04a" ]
    in
    List.indexedMap
        (\i color ->
            let
                tall =
                    modBy 2 i == 0

                dy =
                    if tall then
                        0

                    else
                        1

                h =
                    if tall then
                        7

                    else
                        6
            in
            block (x + i * 2) (y + dy) 2 h color
        )
        colors


chair : Theme -> IBox -> List Pix
chair theme box =
    let
        x =
            box.x

        y =
            box.y
    in
    [ block (x + 5) y 14 10 theme.chairDark
    , block (x + 6) (y + 1) 12 8 theme.chair
    , block (x + 8) (y + 2) 8 6 "#f7f1e6"
    , block (x + 9) (y + 3) 6 4 "#fffaf4"
    , block (x + 10) (y + 4) 2 2 "#c5b0dc"
    , block (x + 12) (y + 5) 2 2 "#8a4c9a"
    , block x (y + 8) 5 8 theme.chairDark
    , block (x + 1) (y + 9) 3 6 theme.chairLight
    , block (x + 19) (y + 8) 5 8 theme.chairDark
    , block (x + 20) (y + 9) 3 6 theme.chair
    , block (x + 2) (y + 14) 20 6 theme.chair
    , block (x + 4) (y + 15) 14 3 theme.chairLight
    , block (x + 18) (y + 10) 6 8 theme.throwA
    , block (x + 19) (y + 11) 2 2 theme.throwB
    , block (x + 22) (y + 11) 2 2 theme.throwB
    , block (x + 19) (y + 14) 2 2 theme.throwB
    , block (x + 22) (y + 14) 2 2 theme.throwB
    , block (x + 4) (y + 20) 3 3 theme.woodD
    , block (x + 17) (y + 20) 3 3 theme.woodD
    ]


bench : Theme -> IBox -> List Pix
bench theme box =
    let
        x =
            box.x

        y =
            box.y
    in
    [ block x (y + 4) box.w 8 theme.chair
    , block (x + 1) (y + 5) (box.w - 2) 4 theme.chairLight
    , block x y 3 14 theme.chairDark
    , block (x + box.w - 3) y 3 14 theme.chairDark
    , block (x + 2) (y + 11) (box.w - 4) 3 theme.woodC
    , block (x + 3) (y + 14) 3 4 theme.woodD
    , block (x + box.w - 6) (y + 14) 3 4 theme.woodD
    , block (x + 6) (y + 1) 10 6 theme.throwA
    , block (x + 7) (y + 2) 8 4 theme.throwB
    ]


table : Theme -> IBox -> List Pix
table theme box =
    let
        x =
            box.x

        y =
            box.y

        w =
            box.w
    in
    [ block x y w 12 theme.woodB
    , block x y w 2 theme.woodA
    , block x (y + 10) w 2 theme.woodC
    , block (x + 2) (y + 12) 3 8 theme.woodD
    , block (x + w - 5) (y + 12) 3 8 theme.woodD
    , block (x + 2) (y + 12) 1 8 theme.woodC
    , block (x + w - 5) (y + 12) 1 8 theme.woodC
    ]


doily : Int -> Int -> List Pix
doily x y =
    [ block (x + 1) y 8 1 "#f7f3ea"
    , block x (y + 1) 10 2 "#fffaf4"
    , block (x + 1) (y + 3) 8 1 "#f7f3ea"
    ]


basket : Theme -> IBox -> List Pix
basket theme box =
    let
        x =
            box.x

        y =
            box.y
    in
    [ block (x + 3) (y - 3) 1 3 theme.woodC
    , block (x + 9) (y - 3) 1 3 theme.woodC
    , block (x + 3) (y - 3) 7 2 theme.woodC
    , block x y box.w 8 theme.woodB
    , block (x + 1) (y + 1) (box.w - 2) 6 theme.woodC
    , block (x + 2) (y + 2) 3 4 theme.leaf
    , block (x + 6) (y + 2) 3 3 "#d4a04a"
    , block x (y + 3) box.w 1 theme.woodA
    ]


sideTable : Theme -> IBox -> List Pix
sideTable theme box =
    let
        x =
            box.x

        y =
            box.y
    in
    [ block x y box.w 6 theme.woodB
    , block x y box.w 1 theme.woodA
    , block (x + 1) (y + 6) 2 5 theme.woodD
    , block (x + box.w - 3) (y + 6) 2 5 theme.woodD
    , block (x + 3) (y - 6) 5 3 "#c5b0dc"
    , block (x + 4) (y - 7) 3 2 "#8a4c9a"
    , block (x + 5) (y - 5) 2 1 "#f0c44a"
    , block (x + 4) (y - 3) 4 3 "#f7f1e6"
    ]


crate : Theme -> IBox -> List Pix
crate theme box =
    let
        x =
            box.x

        y =
            box.y
    in
    [ block x y box.w box.h theme.woodC
    , block (x + 1) (y + 1) (box.w - 2) (box.h - 2) theme.woodB
    , block (x + 2) (y + 4) 3 8 "#6a8f72"
    , block (x + 5) (y + 3) 3 9 "#c47a58"
    , block (x + 8) (y + 5) 3 7 "#7a6494"
    , block (x + 12) (y + 5) 4 6 "#f7f1e6"
    , block (x + 13) (y + 3) 2 3 "#f7f1e6"
    , block (x + 11) (y + 7) 2 2 "#f7f1e6"
    , block (x + 13) (y + 6) 2 2 "#c46b4a"
    ]


door : Theme -> IBox -> List Pix
door theme box =
    let
        x =
            box.x

        y =
            box.y
    in
    [ block (x - 3) y 3 14 theme.woodD
    , block (x + box.w) y 3 14 theme.woodD
    , block x y box.w 14 theme.woodC
    , block (x + 1) y (box.w - 2) 2 theme.woodA
    , block (x + 2) (y + 2) 8 5 theme.woodD
    , block (x + 14) (y + 2) 8 5 theme.woodD
    , block (x + 3) (y + 3) 6 3 theme.woodB
    , block (x + 15) (y + 3) 6 3 theme.woodB
    , block (x + 11) (y + 5) 2 2 "#f0d48a"
    ]


doormat : Theme -> IBox -> List Pix
doormat _ box =
    [ block (box.x - 2) (box.y - 4) (box.w + 4) 3 "#8f7456"
    , block box.x (box.y - 3) box.w 1 "#c4a078"
    ]


peg : Int -> Int -> List Pix
peg x y =
    [ block x y 2 2 "#6e4a28"
    , block (x - 1) (y + 2) 5 10 "#7d5aa6"
    , block x (y + 3) 3 8 "#b494d0"
    , block (x - 1) (y + 10) 5 2 "#6e5094"
    ]


sparkles : Int -> Int -> List Pix
sparkles x y =
    [ spark (x - 2) (y + 3) "#fff6d0"
    , spark (x + 15) (y + 1) "#ffe7a0"
    , spark (x + 17) (y + 7) "#fff6d0"
    , spark (x - 1) (y + 9) "#ffe7a0"
    ]


motes : Light -> List Pix
motes lit =
    case lit of
        NoLight ->
            []

        CenterLight ->
            [ spark 52 40 "#fff6d0"
            , spark 76 48 "#ffe7a0"
            , spark 60 60 "#fff8dc"
            , spark 88 68 "#ffe7a0"
            , spark 46 74 "#fff6d0"
            ]

        LeftLight ->
            [ spark 16 42 "#fff1d4"
            , spark 32 52 "#ffe0b8"
            , spark 48 64 "#fff6e4"
            , spark 24 72 "#ffe7c8"
            ]


giftPixels : Gift -> Int -> Int -> List Pix
giftPixels gift x y =
    case gift of
        NoGift ->
            []

        SealedLetter ->
            [ block x (y + 2) 14 9 "#f4efe4"
            , block x (y + 2) 14 1 "#e4d8c6"
            , block (x + 1) (y + 3) 12 7 "#fffaf4"
            , block (x + 5) (y + 5) 4 4 "#a34d56"
            , block (x + 6) (y + 6) 2 2 "#f6d0cc"
            ]

        PansyBloom ->
            shift x y pansyGlyph.pixels

        RosemarySprig ->
            shift x y rosemaryGlyph.pixels



-- People


hero : Facing -> Int -> Int -> Int -> List Pix
hero facing frame footX footY =
    let
        sprite =
            case ( facing, frame ) of
                ( Down, 1 ) ->
                    heroDownStep

                ( Down, _ ) ->
                    heroDown

                ( Up, _ ) ->
                    heroUp

                ( Left, 1 ) ->
                    heroSideStep

                ( Left, _ ) ->
                    heroSide

                ( Right, 1 ) ->
                    heroSideStep

                ( Right, _ ) ->
                    heroSide

        bob =
            if frame == 1 then
                -2

            else
                0

        placed =
            shift (footX - sprite.width) (footY - sprite.height * 2 + bob) (zoom 2 sprite.pixels)

        turned =
            if facing == Right then
                List.map (mirror footX) placed

            else
                placed
    in
    [ block (footX - 7) (footY - 1) 14 2 "#6b4428"
    , block (footX - 5) footY 10 1 "#8a5a32"
    ]
        ++ turned


heroPalette : List ( Char, String )
heroPalette =
    [ ( 'H', "#3c2c2a" )
    , ( 'L', "#6a4638" )
    , ( 'S', "#f3c6a6" )
    , ( 'E', "#2c2422" )
    , ( 'R', "#e8a898" )
    , ( 'C', "#7d5aa6" )
    , ( 'D', "#5c4084" )
    , ( 'W', "#f7f3ea" )
    , ( 'K', "#ead8c0" )
    , ( 'F', "#4a342c" )
    , ( 'B', "#5c3e78" )
    ]


heroDown : Glyph
heroDown =
    glyph heroPalette """
    ..HHHHHH..
    .HLHHHHHL.
    .HHSSSSHH.
    .HSEESSSEH.
    .HHSSRRSSHH
    ..CDDDDDC.
    .CCCCCCCC.
    .CCWWWWCCB
    .CCCCCCCCB
    ..KKKKKK..
    ..KK..KK..
    ...F..F...
    """


heroDownStep : Glyph
heroDownStep =
    glyph heroPalette """
    ..HHHHHH..
    .HLHHHHHL.
    .HHSSSSHH.
    .HSEESSSEH.
    .HHSSRRSSHH
    ..CDDDDDC.
    .CCCCCCCC.
    .CCWWWWCCB
    .CCCCCCCCB
    ..KKKKKK..
    .KK....KK.
    ..F....F..
    """


heroUp : Glyph
heroUp =
    glyph heroPalette """
    ..HHHHHH..
    .HHHHHHHH.
    .HLHHHHHL.
    .HHHHHHHH.
    ..HHHHHH..
    ..CDDDDDC.
    .CCCCCCCC.
    .CCDDDDCCB
    .CCCCCCCCB
    ..KKKKKK..
    ..KK..KK..
    ...F..F...
    """


heroSide : Glyph
heroSide =
    glyph heroPalette """
    ...HHHHH..
    ..HHHHHHH.
    ..HHSSSHH.
    ..HEESSSH.
    ..HHSRSH..
    ...CCCCC..
    ..CCCCCCC.
    ..CWWWWCCB
    ..CCCCCCCB
    ...KKKKK..
    ...KK.KK..
    ....F.F...
    """


heroSideStep : Glyph
heroSideStep =
    glyph heroPalette """
    ...HHHHH..
    ..HHHHHHH.
    ..HHSSSHH.
    ..HEESSSH.
    ..HHSRSH..
    ...CCCCC..
    ..CCCCCCC.
    ..CWWWWCCB
    ..CCCCCCCB
    ...KKKKK..
    ..KK...KK.
    ...F...F..
    """



-- Icons


pansyIcon : Int -> Svg msg
pansyIcon css =
    iconSvg pansyGlyph css


rosemaryIcon : Int -> Svg msg
rosemaryIcon css =
    iconSvg rosemaryGlyph css


sunIcon : Int -> Svg msg
sunIcon css =
    iconSvg sunGlyph css


cloudIcon : Int -> Svg msg
cloudIcon css =
    iconSvg cloudGlyph css


rainIcon : Int -> Svg msg
rainIcon css =
    iconSvg rainGlyph css


houseIcon : Int -> Svg msg
houseIcon css =
    iconSvg houseGlyph css


featherIcon : Int -> Svg msg
featherIcon css =
    iconSvg featherGlyph css


iconSvg : Glyph -> Int -> Svg msg
iconSvg drawn css =
    let
        size =
            max drawn.width drawn.height
    in
    svg
        [ A.viewBox ("0 0 " ++ String.fromInt size ++ " " ++ String.fromInt size)
        , A.width (String.fromInt css)
        , A.height (String.fromInt css)
        , attribute "shape-rendering" "crispEdges"
        , attribute "aria-hidden" "true"
        , A.class "pixel"
        ]
        (draw drawn.pixels)


pansyPalette : List ( Char, String )
pansyPalette =
    [ ( 'P', "#6b3a86" )
    , ( 'p', "#8a4c9a" )
    , ( 'Y', "#f0c44a" )
    , ( 'W', "#f7f4ee" )
    , ( 'w', "#e4d4f0" )
    , ( 'L', "#3d7a48" )
    , ( 'l', "#5a9a52" )
    , ( 'T', "#c4654a" )
    , ( 't', "#9a4a36" )
    , ( '*', "#fff6d0" )
    ]


pansyGlyph : Glyph
pansyGlyph =
    glyph pansyPalette """
    .....**.........
    ....PPPP..*.....
    ...PYpYP.WWWW...
    ...PPYPP.WYYW...
    ....PPPP..WWW...
    .WWWW....pPp....
    WYpYYW..PYYYP...
    .WWWW....pPp....
    ..lLL..lLL......
    .LLLLLLLLL......
    ..LLL..LLL......
    ....TTTTTT......
    ...TTTTTTTT.....
    ...TTTttTTT.....
    ....TTTTTT......
    ................
    """


rosemaryGlyph : Glyph
rosemaryGlyph =
    glyph pansyPalette """
    ................
    ....l....l......
    ...l.l..l.l.....
    ..l.ll.ll.l.....
    ...l.llll.l.....
    ....l.ll.l......
    .....llll.......
    ......ll........
    ......ll........
    .....TTTTT......
    ....TTTTTTT.....
    ....TTTttTT.....
    .....TTTTT......
    ................
    ................
    ................
    """


vaseGlyph : Glyph
vaseGlyph =
    glyph
        [ ( 'P', "#e7a0b0" )
        , ( 'p', "#f3c0c8" )
        , ( 'Y', "#f0c44a" )
        , ( 'L', "#6a9458" )
        , ( 'V', "#f7f1e6" )
        , ( 'v', "#e6d4c8" )
        ]
        """
    ..PPPP..
    .PPppPP.
    ..PYYP..
    ...LL...
    ...LL...
    ..VVVV..
    ..VVVV..
    .vvvvvv.
    """


sunGlyph : Glyph
sunGlyph =
    glyph
        [ ( 'Y', "#f0c44a" )
        , ( 'y', "#ffe7a0" )
        ]
        """
    ......Y.......
    ...Y..Y..Y....
    ......Y.......
    ....YYYYY.....
    ...YYYYYYY....
    ..YYYYyyYYYY..
    ..YYYYYYYYYY..
    ...YYYYYYY....
    ....YYYYY.....
    ......Y.......
    ...Y..Y..Y....
    ......Y.......
    """


cloudGlyph : Glyph
cloudGlyph =
    glyph
        [ ( 'c', "#d5dde4" )
        , ( 'C', "#f7f4ee" )
        ]
        """
    ......ccc.....
    ....cccccccc..
    ...ccCCCCccc..
    ..cccccccccccc
    ..cccccccccccc
    ...cccccccccc.
    ....cccccccc..
    """


rainGlyph : Glyph
rainGlyph =
    glyph
        [ ( 'c', "#b7c4d0" )
        , ( 'C', "#eef2f5" )
        , ( 'b', "#7ea0c0" )
        ]
        """
    .....ccc......
    ...cccccccc...
    ..ccCCCCccc...
    .cccccccccccc.
    ..cccccccccc..
    ....b..b..b...
    ...b..b..b....
    ..b..b..b.....
    """


houseGlyph : Glyph
houseGlyph =
    glyph
        [ ( 'h', "#c4894a" )
        , ( 'H', "#a87434" )
        , ( 'w', "#9fd4f2" )
        , ( 'd', "#6e4a28" )
        , ( 'W', "#f7f1e6" )
        ]
        """
    ......h.......
    .....hhh......
    ....hhhhh.....
    ...hhhhhhh....
    ..HHHHHHHHHH..
    ....WWWWWW....
    ....WWwwWW....
    ....WWWWWW....
    ....WWdWW.....
    ....WWdWW.....
    ....WWWWWW....
    """


featherGlyph : Glyph
featherGlyph =
    glyph
        [ ( 'f', "#f7f4ee" )
        , ( 'F', "#d4c4e4" )
        , ( 'q', "#6e5094" )
        ]
        """
    .......f......
    ......fF......
    .....fFF......
    ....fFFF......
    ...fFFFF......
    ..fFFFFq......
    .fFFFq........
    fFFq..........
    q.............
    """



-- Glyph helpers


glyph : List ( Char, String ) -> String -> Glyph
glyph palette art =
    let
        rows =
            artLines art

        height =
            List.length rows

        width =
            rows |> List.map String.length |> List.maximum |> Maybe.withDefault 0

        padded =
            List.map (\line -> line ++ String.repeat (max 0 (width - String.length line)) " ") rows
    in
    { width = width
    , height = height
    , pixels = paintRows palette padded
    }


artLines : String -> List String
artLines art =
    let
        raw =
            String.lines art |> dropBlankEnds

        margin =
            raw
                |> List.filter (\line -> String.trim line /= "")
                |> List.map (\line -> String.length line - String.length (String.trimLeft line))
                |> List.minimum
                |> Maybe.withDefault 0
    in
    List.map (\line -> String.dropLeft margin line) raw


dropBlankEnds : List String -> List String
dropBlankEnds lines =
    lines
        |> dropEmpty
        |> List.reverse
        |> dropEmpty
        |> List.reverse


dropEmpty : List String -> List String
dropEmpty lines =
    case lines of
        "" :: rest ->
            dropEmpty rest

        _ ->
            lines


paintRows : List ( Char, String ) -> List String -> List Pix
paintRows palette rows =
    List.indexedMap
        (\y line ->
            String.toList line
                |> List.indexedMap
                    (\x ch ->
                        case colorOf ch palette of
                            Just hex ->
                                Just
                                    { x = x
                                    , y = y
                                    , w = 1
                                    , h = 1
                                    , fill = hex
                                    , twinkle = ch == '*'
                                    }

                            Nothing ->
                                Nothing
                    )
                |> List.filterMap identity
        )
        rows
        |> List.concat


colorOf : Char -> List ( Char, String ) -> Maybe String
colorOf ch palette =
    case palette of
        [] ->
            Nothing

        ( candidate, hex ) :: rest ->
            if candidate == ch then
                Just hex

            else
                colorOf ch rest
