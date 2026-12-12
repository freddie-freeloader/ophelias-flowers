module Update exposing (Flags, Msg(..), init, subscriptions, update)

{-| How the cottage answers a walk, a tap, or a letter.
-}

import Browser.Dom as Dom
import Browser.Events
import Geom exposing (Body)
import Model exposing (Model)
import Rooms
import Set
import Task
import Time
import Types exposing (Card(..), Facing(..), Gift(..), PansyPage(..), Place(..), Sky(..), SpotId(..))


type alias Flags =
    { width : Float
    , height : Float
    , reducedMotion : Bool
    }


type Msg
    = NoOp
    | Tick Time.Posix
    | Resized Float Float
    | Visibility Browser.Events.Visibility
    | KeyChanged Bool String Bool
    | TouchChanged Bool String
    | Pointed Float Float
    | Interact
    | CloseCard
    | GoHome
    | GoVisit
    | ChooseSky Sky
    | OpenPansyLetter
    | ClosePansyLetter
    | PansyNote String
    | SealPansy
    | UnsealPansy
    | DearName String
    | DearNote String
    | SealDear
    | UnsealDear
    | LeaveGift Gift
    | TakeGift


init : Flags -> ( Model, Cmd Msg )
init flags =
    let
        room =
            Rooms.for Home
    in
    ( { place = Home
      , x = room.spawn.x
      , y = room.spawn.y
      , facing = room.facingIn
      , stepping = False
      , keys = Set.empty
      , touch = Set.empty
      , route = []
      , marker = Nothing
      , card = NoCard
      , sky = Sunny
      , pansyNote = ""
      , pansySealed = False
      , dearName = ""
      , dearNote = ""
      , dearSealed = False
      , gift = NoGift
      , giftNote = ""
      , width = flags.width
      , height = flags.height
      , reducedMotion = flags.reducedMotion
      , now = 0
      , hintSeen = False
      }
    , focus "game-root"
    )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Browser.Events.onResize (\w h -> Resized (toFloat w) (toFloat h))
        , Browser.Events.onVisibilityChange Visibility
        , if needsFrame model then
            Browser.Events.onAnimationFrame Tick

          else
            Sub.none
        ]


needsFrame : Model -> Bool
needsFrame model =
    not (Set.isEmpty model.keys)
        || not (Set.isEmpty model.touch)
        || (model.route /= [])
        || (model.place == Home && model.sky == Rainy && not model.reducedMotion)


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        NoOp ->
            ( model, Cmd.none )

        Tick posix ->
            ( step (millis posix) model, Cmd.none )

        Resized w h ->
            ( { model | width = w, height = h }, Cmd.none )

        Visibility visibility ->
            case visibility of
                Browser.Events.Hidden ->
                    ( { model | keys = Set.empty, touch = Set.empty }, Cmd.none )

                Browser.Events.Visible ->
                    ( model, Cmd.none )

        KeyChanged True "Escape" _ ->
            close model

        KeyChanged True key typing ->
            if typing then
                ( model, Cmd.none )

            else if (key == "Enter" || key == " " || key == "Spacebar") && model.card == NoCard then
                interact model

            else
                case direction key of
                    Just dir ->
                        ( hold True dir model, Cmd.none )

                    Nothing ->
                        ( model, Cmd.none )

        KeyChanged False key _ ->
            case direction key of
                Just dir ->
                    ( hold False dir model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        TouchChanged down dir ->
            ( holdTouch down dir model, Cmd.none )

        Pointed clientX clientY ->
            pointed clientX clientY model

        Interact ->
            if model.card == NoCard then
                interact model

            else
                ( model, Cmd.none )

        CloseCard ->
            close model

        GoHome ->
            travel Home model

        GoVisit ->
            travel DearHouse model

        ChooseSky sky ->
            ( { model | sky = sky }, Cmd.none )

        OpenPansyLetter ->
            ( { model | card = PansyCard LetterPage }, Cmd.none )

        ClosePansyLetter ->
            ( { model | card = PansyCard SkyPage }, Cmd.none )

        PansyNote note ->
            ( { model | pansyNote = note }, Cmd.none )

        SealPansy ->
            ( { model | pansySealed = True }, Cmd.none )

        UnsealPansy ->
            ( { model | pansySealed = False }, Cmd.none )

        DearName name ->
            ( { model | dearName = name }, Cmd.none )

        DearNote note ->
            ( { model | dearNote = note }, Cmd.none )

        SealDear ->
            ( { model | dearSealed = True }, Cmd.none )

        UnsealDear ->
            ( { model
                | dearSealed = False
                , gift =
                    if model.gift == SealedLetter then
                        NoGift

                    else
                        model.gift
              }
            , Cmd.none
            )

        LeaveGift kind ->
            ( leave kind model, Cmd.none )

        TakeGift ->
            ( { model | gift = NoGift, giftNote = "" }, Cmd.none )


hold : Bool -> String -> Model -> Model
hold down dir model =
    if model.card /= NoCard then
        model

    else
        { model
            | keys =
                if down then
                    Set.insert dir model.keys

                else
                    Set.remove dir model.keys
            , route = []
            , marker = Nothing
        }


direction : String -> Maybe String
direction key =
    case key of
        "ArrowUp" ->
            Just "up"

        "ArrowDown" ->
            Just "down"

        "ArrowLeft" ->
            Just "left"

        "ArrowRight" ->
            Just "right"

        "w" ->
            Just "up"

        "a" ->
            Just "left"

        "s" ->
            Just "down"

        "d" ->
            Just "right"

        "W" ->
            Just "up"

        "A" ->
            Just "left"

        "S" ->
            Just "down"

        "D" ->
            Just "right"

        _ ->
            Nothing


leave : Gift -> Model -> Model
leave kind model =
    case kind of
        SealedLetter ->
            if model.dearSealed then
                { model | gift = SealedLetter, giftNote = "" }

            else
                { model | giftNote = "Seal a letter beside the rosemary at home, then it can come here." }

        NoGift ->
            model

        _ ->
            { model | gift = kind, giftNote = "" }


travel : Place -> Model -> ( Model, Cmd Msg )
travel place model =
    if model.place == place then
        ( model, Cmd.none )

    else
        let
            room =
                Rooms.for place
        in
        ( { model
            | place = place
            , x = room.spawn.x
            , y = room.spawn.y
            , facing = room.facingIn
            , stepping = False
            , keys = Set.empty
            , touch = Set.empty
            , route = []
            , marker = Nothing
            , card = NoCard
          }
        , focus "game-root"
        )


close : Model -> ( Model, Cmd Msg )
close model =
    ( { model | card = NoCard, giftNote = "" }, focus "game-root" )


interact : Model -> ( Model, Cmd Msg )
interact model =
    case Rooms.nearest model.x model.y (Rooms.for model.place) of
        Just spot ->
            openSpot spot model

        Nothing ->
            ( model, Cmd.none )


openSpot : Rooms.Spot -> Model -> ( Model, Cmd Msg )
openSpot spot model =
    let
        card =
            case spot.id of
                Pansies ->
                    PansyCard SkyPage

                Rosemaries ->
                    RosemaryCard

                GiftTable ->
                    GiftCard
    in
    ( { model
        | card = card
        , route = []
        , marker = Nothing
        , keys = Set.empty
        , touch = Set.empty
        , stepping = False
        , hintSeen = True
        , giftNote = ""
        , facing = turn (spot.focus.x - model.x) (spot.focus.y - model.y) model.facing
      }
    , focus "sheet-close"
    )


pointed : Float -> Float -> Model -> ( Model, Cmd Msg )
pointed clientX clientY model =
    let
        px =
            Geom.pixelSize model.width model.height Rooms.width Rooms.height

        padX =
            (model.width - toFloat (Rooms.width * px)) / 2

        padY =
            (model.height - toFloat (Rooms.height * px)) / 2

        x =
            (clientX - padX) / toFloat px

        y =
            (clientY - padY) / toFloat px

        room =
            Rooms.for model.place
    in
    if x < 0 || y < 0 || x > toFloat Rooms.width || y > toFloat Rooms.height then
        ( model, Cmd.none )

    else
        case Rooms.spotAt x y room of
            Just spot ->
                openSpot spot model

            Nothing ->
                if model.card /= NoCard then
                    ( model, Cmd.none )

                else
                    let
                        path =
                            Geom.route Rooms.grid room.solids (Geom.body model.x model.y) (Geom.body x y)
                    in
                    ( { model
                        | route = path
                        , marker = last path
                      }
                    , focus "game-root"
                    )


step : Float -> Model -> Model
step now model =
    let
        dt =
            if model.now == 0 then
                0

            else
                min 0.05 ((now - model.now) / 1000)

        dirs =
            Set.union model.keys model.touch

        steering =
            not (Set.isEmpty dirs)

        here =
            Geom.body model.x model.y

        routeNow =
            if steering then
                []

            else
                dropReached model.route here

        wish =
            case routeNow of
                next :: _ ->
                    { dx = 0, dy = 0, target = Just next }

                [] ->
                    { dx = axis "right" "left" dirs
                    , dy = axis "down" "up" dirs
                    , target = Nothing
                    }

        room =
            Rooms.for model.place

        moved =
            Geom.move room.solids (54 * dt) wish here

        routeLeft =
            if steering then
                []

            else
                dropReached routeNow moved.body

        stuck =
            dt
                > 0
                && (case routeNow of
                        next :: _ ->
                            not moved.moving && Geom.distance moved.body next > 2.2

                        [] ->
                            False
                   )
    in
    { model
        | now = now
        , x = moved.body.x
        , y = moved.body.y
        , stepping = moved.moving
        , route =
            if stuck then
                []

            else
                routeLeft
        , marker =
            if steering || stuck || routeLeft == [] then
                Nothing

            else
                model.marker
        , facing =
            turn (moved.body.x - model.x) (moved.body.y - model.y) model.facing
    }


dropReached : List Body -> Body -> List Body
dropReached path here =
    case path of
        [] ->
            []

        next :: rest ->
            if Geom.distance here next <= 2.2 then
                dropReached rest here

            else
                path


axis : String -> String -> Set.Set String -> Float
axis positive negative dirs =
    let
        pos =
            if Set.member positive dirs then
                1

            else
                0

        neg =
            if Set.member negative dirs then
                1

            else
                0
    in
    toFloat (pos - neg)


turn : Float -> Float -> Facing -> Facing
turn dx dy prev =
    if abs dx < 0.12 && abs dy < 0.12 then
        prev

    else if abs dx > abs dy then
        if dx > 0 then
            Right

        else
            Left

    else if dy > 0 then
        Down

    else
        Up


last : List Body -> Maybe Body
last path =
    List.head (List.reverse path)


millis : Time.Posix -> Float
millis time =
    toFloat (Time.posixToMillis time)


focus : String -> Cmd Msg
focus id =
    Task.attempt (\_ -> NoOp) (Dom.focus id)


holdTouch : Bool -> String -> Model -> Model
holdTouch down dir model =
    if model.card /= NoCard then
        { model | touch = Set.empty }

    else
        { model
            | touch =
                if down then
                    Set.insert dir model.touch

                else
                    Set.remove dir model.touch
            , route = []
            , marker = Nothing
        }
