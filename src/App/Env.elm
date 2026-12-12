module App.Env exposing (Env, init)

{-| Cross-screen environment: settings, seed, motion prefs.
-}

import Anim.Engine.Transition as Transition
import Anim.Property.Opacity as Opacity
import Anim.Property.Scale as Scale
import Local.Settings as Settings exposing (Settings)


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
    , motion =
        Transition.init
            [ Opacity.init "toast" 0
            , Opacity.init "shout" 0
            , Opacity.init "modal" 1
            , Scale.init "toast" 1
            , Scale.init "shout" 1
            , Scale.init "modal" 1
            ]
    }
