module Ui.Motion exposing (bumpModal, bumpShout, bumpToast, init)

{-| Toast / shout / modal motion keys and bump animations.
-}

import Anim.Engine.Transition as Transition
import Anim.Property.Opacity as Opacity
import Anim.Property.Scale as Scale


init : Transition.AnimState
init =
    Transition.init
        [ Opacity.init "toast" 0
        , Opacity.init "shout" 0
        , Opacity.init "modal" 1
        , Scale.init "toast" 1
        , Scale.init "shout" 1
        , Scale.init "modal" 1
        ]


bumpToast : Transition.AnimState -> Transition.AnimState
bumpToast st =
    Transition.animate st <|
        Transition.for "toast"
            >> Transition.duration 320
            >> Opacity.begin
            >> Opacity.from 0
            >> Opacity.to 1
            >> Opacity.end
            >> Scale.begin
            >> Scale.from 0.6
            >> Scale.to 1
            >> Scale.end


bumpShout : Transition.AnimState -> Transition.AnimState
bumpShout st =
    Transition.animate st <|
        Transition.for "shout"
            >> Transition.duration 420
            >> Opacity.begin
            >> Opacity.from 0
            >> Opacity.to 1
            >> Opacity.end
            >> Scale.begin
            >> Scale.from 0.3
            >> Scale.to 1
            >> Scale.end


bumpModal : Transition.AnimState -> Transition.AnimState
bumpModal st =
    Transition.animate st <|
        Transition.for "modal"
            >> Transition.duration 280
            >> Opacity.begin
            >> Opacity.from 0
            >> Opacity.to 1
            >> Opacity.end
            >> Scale.begin
            >> Scale.from 0.92
            >> Scale.to 1
            >> Scale.end
