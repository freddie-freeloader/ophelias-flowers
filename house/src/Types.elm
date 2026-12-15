module Types exposing
    ( Card(..)
    , Facing(..)
    , Gift(..)
    , PansyPage(..)
    , Place(..)
    , Sky(..)
    , SpotId(..)
    )

{-| The cottage's small set of states.
-}


type Place
    = Home
    | DearHouse


type Sky
    = Sunny
    | Cloudy
    | Rainy


type Gift
    = NoGift
    | SealedLetter
    | PansyBloom
    | RosemarySprig


type Facing
    = Up
    | Down
    | Left
    | Right


type SpotId
    = Pansies
    | Rosemaries
    | GiftTable


type Card
    = NoCard
    | PansyCard PansyPage
    | RosemaryCard
    | GiftCard


type PansyPage
    = SkyPage
    | LetterPage
