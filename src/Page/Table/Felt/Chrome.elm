module Page.Table.Felt.Chrome exposing
    ( CardFace
    , Config
    , MatchChrome
    , PauseChrome(..)
    , PromptChrome(..)
    , SeatChip
    , SnapshotChrome
    , State
    , takeAt
    )

{-| Felt chrome types + shared helpers. No Html.
-}

import Anim.Engine.Transition as Transition
import Domain.Match exposing (Match)
import Fx.Overlay exposing (Overlay)
import Online.Protocol as Protocol
import Settings exposing (Settings, Speed)



-- PUBLIC TYPES


{-| Projected felt chrome — adapters never build Html for seats / pile / act / overlays.
-}
type alias State =
    { timerText : String
    , timerLow : Bool
    , discardX : Int
    , seats : List SeatChip
    , me : Int
    , topCards : List CardFace
    , pileCount : Int
    , burned : Int
    , slapId : Maybe Int
    , claim : String
    , claimHot : Bool
    , log : List String
    , actEnabled : Bool
    , actTitle : String
    , actSubtitle : String
    , actCount : String
    , actShowAfk : Bool
    , afkLeft : Maybe Float
    , fxOverlay : Overlay
    , prompt : Maybe PromptChrome
    , pause : PauseChrome
    , netNote : Maybe String
    , swapSel : Maybe Int
    }


type alias Config msg =
    { onTap : msg
    , onPauseMenu : msg
    , onResume : msg
    , onDismissMenu : msg
    , onRequestPause : msg
    , onLeave : msg
    , onPickTarget : Int -> msg
    , onPlayDrawn : Int -> msg
    , onSwapToggle : Int -> msg
    , onSwapFinish : msg
    , setSpeed : Speed -> msg
    , setAuto : Bool -> msg
    , settings : Settings
    , motion : Transition.AnimState
    , motionMsg : Transition.AnimMsg -> msg
    , reducedMotion : Bool
    }



-- INTERNAL CHROME


type alias SeatChip =
    { name : String
    , countLabel : String
    , layers : Int
    , alive : Bool
    , human : Bool
    , isMe : Bool
    , turn : Bool
    , canTap : Bool
    , showAfk : Bool
    , takeHere : Bool
    , takeN : Int
    }


type alias CardFace =
    { id : Int
    , rank : String
    , suit : String
    , special : Bool
    }


type PromptChrome
    = ChromeRegPick
        { targetName : String
        , leftLabel : String
        , deckLen : Int
        , showAfk : Bool
        }
    | ChromeRegPlay
        { cards : List ( CardFace, String )
        , showAfk : Bool
        }
    | ChromeSwap
        { eligible : List { index : Int, name : String, count : Int }
        , showAfk : Bool
        }


type PauseChrome
    = NoPause
    | HostLocalPause
    | GuestPaused { message : String, canResume : Bool }
    | GuestMenu { autoplay : Maybe Bool }


type alias MatchChrome =
    { match : Match
    , tLeft : Float
    , afkLeft : Maybe Float
    , slapId : Maybe Int
    , log : List String
    , paused : Bool
    , menuOpen : Bool
    , swapSel : Maybe Int
    , fxOverlay : Overlay
    , autoForSeat : Int -> Bool
    }


type alias SnapshotChrome =
    { snap : Protocol.Snapshot
    , meId : String
    , displayTl : Float
    , slapId : Maybe Int
    , menuOpen : Bool
    , swapSel : Maybe Int
    , fxOverlay : Overlay
    , netNote : String
    }


takeAt : Int -> Overlay -> ( Bool, Int )
takeAt i fxOverlay =
    case fxOverlay.take of
        Just t ->
            ( t.owner == i, t.n )

        Nothing ->
            ( False, 0 )
