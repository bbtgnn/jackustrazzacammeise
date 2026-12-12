module App.Env exposing (Env, init)

{-| Cross-screen environment: settings, seed, motion prefs.
-}

import Anim.Engine.Transition as Transition
import Settings exposing (Settings)
import Ui.Motion as Motion


type alias Env =
    { settings : Settings
    , seed : Int
    , reducedMotion : Bool
    , motion : Transition.AnimState
    }


init : Bool -> Env
init reducedMotion =
    { settings = Settings.defaults
    , seed = 1
    , reducedMotion = reducedMotion
    , motion = Motion.init
    }
