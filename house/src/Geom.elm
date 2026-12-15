module Geom exposing
    ( Body
    , Box
    , Grid
    , body
    , box
    , contains
    , distance
    , foot
    , move
    , overlaps
    , pixelSize
    , route
    , slide
    )

{-| Movement, collision, and click-to-walk routes.

Routes are A\* on a four-pixel grid. The cottage is small, so the search stays tiny.

-}

import Dict
import Set


type alias Body =
    { x : Float
    , y : Float
    }


type alias Box =
    { x : Float
    , y : Float
    , w : Float
    , h : Float
    }


type alias Grid =
    { width : Float
    , height : Float
    , cell : Float
    }


body : Float -> Float -> Body
body x y =
    { x = x, y = y }


box : Float -> Float -> Float -> Float -> Box
box x y w h =
    { x = x, y = y, w = w, h = h }


distance : Body -> Body -> Float
distance a b =
    let
        dx =
            a.x - b.x

        dy =
            a.y - b.y
    in
    sqrt (dx * dx + dy * dy)


overlaps : Box -> Box -> Bool
overlaps a b =
    (a.x < b.x + b.w)
        && (a.x + a.w > b.x)
        && (a.y < b.y + b.h)
        && (a.y + a.h > b.y)


contains : Box -> Float -> Float -> Bool
contains area x y =
    (x >= area.x)
        && (x < area.x + area.w)
        && (y >= area.y)
        && (y < area.y + area.h)


{-| Feet, not the whole sprite. The head may overlap a table; the feet may not.
-}
foot : Body -> Box
foot here =
    { x = here.x - 4
    , y = here.y - 2
    , w = 8
    , h = 3
    }


hits : List Box -> Body -> Bool
hits solids here =
    List.any (overlaps (foot here)) solids


{-| Try x, then y, so a blocked axis still slides along the free one.
-}
slide : List Box -> Float -> Float -> Body -> Body
slide solids dx dy here =
    let
        afterX =
            if hits solids { here | x = here.x + dx } then
                here

            else
                { here | x = here.x + dx }
    in
    if hits solids { afterX | y = afterX.y + dy } then
        afterX

    else
        { afterX | y = afterX.y + dy }


move :
    List Box
    -> Float
    -> { dx : Float, dy : Float, target : Maybe Body }
    -> Body
    -> { body : Body, moving : Bool, arrived : Bool }
move solids speed wish here =
    let
        ( dx, dy, wantArrival ) =
            case wish.target of
                Just goal ->
                    let
                        rx =
                            goal.x - here.x

                        ry =
                            goal.y - here.y

                        dist =
                            sqrt (rx * rx + ry * ry)
                    in
                    if dist <= 1.2 then
                        ( 0, 0, True )

                    else if dist <= speed then
                        ( rx, ry, True )

                    else
                        ( rx / dist * speed, ry / dist * speed, False )

                Nothing ->
                    let
                        len =
                            sqrt (wish.dx * wish.dx + wish.dy * wish.dy)
                    in
                    if len < 0.01 then
                        ( 0, 0, False )

                    else
                        ( wish.dx / len * speed, wish.dy / len * speed, False )

        next =
            slide solids dx dy here
    in
    { body = next
    , moving = abs (next.x - here.x) > 0.001 || abs (next.y - here.y) > 0.001
    , arrived =
        wantArrival
            && abs (next.x - (here.x + dx))
            < 0.001
            && abs (next.y - (here.y + dy))
            < 0.001
    }


pixelSize : Float -> Float -> Int -> Int -> Int
pixelSize viewW viewH roomW roomH =
    let
        fitW =
            floor (viewW / toFloat roomW)

        fitH =
            floor (viewH / toFloat roomH)
    in
    clamp 2 12 (min fitW fitH)


{-| Waypoint centers from `start` toward `goal`.
Empty when already there, or when no walkable route exists.
-}
route : Grid -> List Box -> Body -> Body -> List Body
route grid solids start goal =
    let
        startCell =
            toCell grid start
    in
    case nearestWalkable grid solids (toCell grid goal) of
        Nothing ->
            []

        Just goalCell ->
            if startCell == goalCell then
                []

            else
                astar grid solids startCell goalCell
                    |> List.drop 1
                    |> List.map (cellCenter grid)


toCell : Grid -> Body -> ( Int, Int )
toCell grid here =
    ( floor (here.x / grid.cell), floor (here.y / grid.cell) )


cellCenter : Grid -> ( Int, Int ) -> Body
cellCenter grid ( cx, cy ) =
    { x = (toFloat cx + 0.5) * grid.cell
    , y = (toFloat cy + 0.5) * grid.cell
    }


inGrid : Grid -> ( Int, Int ) -> Bool
inGrid grid ( cx, cy ) =
    let
        cols =
            floor (grid.width / grid.cell)

        rows =
            floor (grid.height / grid.cell)
    in
    cx >= 0 && cy >= 0 && cx < cols && cy < rows


walkable : Grid -> List Box -> ( Int, Int ) -> Bool
walkable grid solids cell =
    inGrid grid cell && not (hits solids (cellCenter grid cell))


nearestWalkable : Grid -> List Box -> ( Int, Int ) -> Maybe ( Int, Int )
nearestWalkable grid solids origin =
    List.range 0 8
        |> List.concatMap (ring origin)
        |> List.filter (walkable grid solids)
        |> List.head


ring : ( Int, Int ) -> Int -> List ( Int, Int )
ring ( cx, cy ) radius =
    if radius == 0 then
        [ ( cx, cy ) ]

    else
        let
            xs =
                List.range (cx - radius) (cx + radius)

            ys =
                List.range (cy - radius + 1) (cy + radius - 1)
        in
        List.map (\x -> ( x, cy - radius )) xs
            ++ List.map (\x -> ( x, cy + radius )) xs
            ++ List.map (\y -> ( cx - radius, y )) ys
            ++ List.map (\y -> ( cx + radius, y )) ys


type alias Step =
    { cell : ( Int, Int )
    , g : Int
    , f : Int
    }


astar : Grid -> List Box -> ( Int, Int ) -> ( Int, Int ) -> List ( Int, Int )
astar grid solids start goal =
    search
        grid
        solids
        goal
        (Dict.singleton start 0)
        Dict.empty
        Set.empty
        [ { cell = start, g = 0, f = octile start goal } ]
        2500
        |> reconstruct start goal


search :
    Grid
    -> List Box
    -> ( Int, Int )
    -> Dict.Dict ( Int, Int ) Int
    -> Dict.Dict ( Int, Int ) ( Int, Int )
    -> Set.Set ( Int, Int )
    -> List Step
    -> Int
    -> Dict.Dict ( Int, Int ) ( Int, Int )
search grid solids goal gScore came closed open fuel =
    if fuel <= 0 then
        came

    else
        case List.sortBy .f open of
            [] ->
                came

            current :: rest ->
                let
                    known =
                        Maybe.withDefault 1000000 (Dict.get current.cell gScore)
                in
                if current.cell == goal then
                    came

                else if Set.member current.cell closed || current.g > known then
                    search grid solids goal gScore came closed rest (fuel - 1)

                else
                    let
                        nextClosed =
                            Set.insert current.cell closed

                        ( nextOpen, nextScore, nextCame ) =
                            List.foldl
                                (relax grid solids goal current nextClosed)
                                ( rest, gScore, came )
                                (neighbors current.cell)
                    in
                    search grid solids goal nextScore nextCame nextClosed nextOpen (fuel - 1)


relax :
    Grid
    -> List Box
    -> ( Int, Int )
    -> Step
    -> Set.Set ( Int, Int )
    -> ( Int, Int )
    -> ( List Step, Dict.Dict ( Int, Int ) Int, Dict.Dict ( Int, Int ) ( Int, Int ) )
    -> ( List Step, Dict.Dict ( Int, Int ) Int, Dict.Dict ( Int, Int ) ( Int, Int ) )
relax grid solids goal current closed next ( open, gScore, came ) =
    let
        ( nx, ny ) =
            next

        ( cx, cy ) =
            current.cell

        diagonal =
            nx /= cx && ny /= cy

        stepOk =
            walkable grid solids next
                && not (Set.member next closed)
                && (not diagonal || (walkable grid solids ( nx, cy ) && walkable grid solids ( cx, ny )))

        cost =
            if diagonal then
                14

            else
                10

        tentative =
            current.g + cost

        old =
            Maybe.withDefault 1000000 (Dict.get next gScore)
    in
    if not stepOk || tentative >= old then
        ( open, gScore, came )

    else
        ( { cell = next, g = tentative, f = tentative + octile next goal }
            :: List.filter (\step -> step.cell /= next) open
        , Dict.insert next tentative gScore
        , Dict.insert next current.cell came
        )


neighbors : ( Int, Int ) -> List ( Int, Int )
neighbors ( cx, cy ) =
    [ ( cx + 1, cy )
    , ( cx - 1, cy )
    , ( cx, cy + 1 )
    , ( cx, cy - 1 )
    , ( cx + 1, cy + 1 )
    , ( cx + 1, cy - 1 )
    , ( cx - 1, cy + 1 )
    , ( cx - 1, cy - 1 )
    ]


{-| Octile distance for 10-orthogonal / 14-diagonal steps.
-}
octile : ( Int, Int ) -> ( Int, Int ) -> Int
octile ( x1, y1 ) ( x2, y2 ) =
    let
        dx =
            abs (x1 - x2)

        dy =
            abs (y1 - y2)
    in
    10 * max dx dy + 4 * min dx dy


reconstruct : ( Int, Int ) -> ( Int, Int ) -> Dict.Dict ( Int, Int ) ( Int, Int ) -> List ( Int, Int )
reconstruct start goal came =
    if Dict.get goal came == Nothing then
        []

    else
        walkBack start goal came [] 400


walkBack : ( Int, Int ) -> ( Int, Int ) -> Dict.Dict ( Int, Int ) ( Int, Int ) -> List ( Int, Int ) -> Int -> List ( Int, Int )
walkBack start cell came acc depth =
    if cell == start then
        cell :: acc

    else if depth <= 0 then
        []

    else
        case Dict.get cell came of
            Just parent ->
                walkBack start parent came (cell :: acc) (depth - 1)

            Nothing ->
                []
