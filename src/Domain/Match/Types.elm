module Domain.Match.Types exposing
    ( Action(..)
    , Answer(..)
    , Claim
    , Drawn
    , Mode(..)
    , Phase(..)
    , Prompt(..)
    , RegStage(..)
    , RegState
    , Seat
    , SwapState
    )

{-| Importer-facing Match types (custom types + seat/claim aliases).
-}

import Domain.Card exposing (Card)


type alias Seat =
    { name : String
    , cpu : Bool
    , deck : List Card
    , alive : Bool
    , outOrder : Int
    }


type alias Claim =
    { owner : Int
    , kind : String
    , left : Maybe Int
    , last : Bool
    }


type RegStage
    = Pick
    | RegPlay


type alias Drawn =
    { card : Card
    , from : Int
    }


type alias RegState =
    { seat : Int
    , kk : Int
    , stage : RegStage
    , targets : List Int
    , ti : Int
    , left : Int
    , drawn : List Drawn
    }


type alias SwapState =
    { seat : Int
    , eligible : List Int
    , exempt : List Int
    }


type Prompt
    = Regolamento RegState
    | Swap SwapState


type Phase
    = Play
    | Jack
    | Timer


{-| Caller-facing Match Mode: free play / Prompt / Jack / Timer are mutually exclusive.
-}
type Mode
    = Playing
    | Prompting Prompt
    | Jacking
    | Timing


type Answer
    = PickFromTarget Int
    | PlayDrawn Int
    | SwapSeats Int Int
    | Done


type Action
    = Step
    | ExpireTimer
    | Answer Answer
    | ExpireAfk
