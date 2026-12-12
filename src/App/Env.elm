module App.Env exposing (Env, bumpFrames, init)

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


{-| Apply toast/shout/modal/menu edge-triggers from prev→next chrome frames.
-}
bumpFrames : Motion.Frame -> Motion.Frame -> Env -> Env
bumpFrames prev next env =
    { env | motion = Motion.edgeBump prev next env.motion }
