module Ui.Motion exposing (Frame, edgeBump, init)

{-| Toast / shout / modal motion keys, bump animations, and edge-triggers.

Callers supply prev→next chrome `Frame`s; edge rules (toast/shout/modal/menu)
live once here.

-}

import Anim.Engine.Transition as Transition
import Anim.Property.Opacity as Opacity
import Anim.Property.Scale as Scale
import Fx.Overlay exposing (Overlay)


{-| Chrome facts for one apply tick. Local/Host set `prompting` from Match;
Guest leaves it False and sets `finished` from snap over/go.
-}
type alias Frame =
    { overlay : Overlay
    , menuOpen : Bool
    , prompting : Bool
    , finished : Bool
    }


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


{-| Edge-trigger toast/shout/modal/menu bumps from prev→next frames.

Modal fires on prompt-appeared or just-finished (not while a flag stays set),
so clock ticks during Over do not restart the modal from opacity 0.

-}
edgeBump : Frame -> Frame -> Transition.AnimState -> Transition.AnimState
edgeBump prev next st =
    let
        promptAppeared =
            not prev.prompting && next.prompting

        -- Edge-trigger only: re-bumping every Clock tick while finished
        -- (Over still carries Match via query/match) restarts the
        -- modal animation from opacity 0 and looks like a frozen Over screen.
        justFinished =
            not prev.finished && next.finished

        menuOpened =
            next.menuOpen && not prev.menuOpen
    in
    st
        |> (\ms ->
                if next.overlay.toast /= Nothing && next.overlay.toast /= prev.overlay.toast then
                    bumpToast ms

                else
                    ms
           )
        |> (\ms ->
                if next.overlay.shout /= Nothing && next.overlay.shout /= prev.overlay.shout then
                    bumpShout ms

                else
                    ms
           )
        |> (\ms ->
                if promptAppeared || justFinished then
                    bumpModal ms

                else
                    ms
           )
        |> (\ms ->
                if menuOpened then
                    bumpModal ms

                else
                    ms
           )
