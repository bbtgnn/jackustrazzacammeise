module Loom.Effect exposing
    ( Effect, perform
    , none, batch, focus, dispatch
    , inspect
    )

{-| Side effects requested by Loom components, such as moving focus.

Elm views can't touch the DOM, so components that need to move focus (roving
tabindex, typeahead, …) emit an `Effect` instead. Wire every stateless Loom
component through a single message:

    type Msg
        = Loom (Effect Msg)
        | SelectTab Tab

    update msg model =
        case msg of
            Loom effect ->
                ( model, Loom.Effect.perform Loom effect )

            SelectTab tab ->
                ( { model | tab = tab }, Cmd.none )

@docs Effect, perform


# Building effects

@docs none, batch, focus, dispatch


# Testing

@docs inspect

-}

import Browser.Dom as Dom
import Task


{-| -}
type Effect msg
    = Effect (List (Step msg))


type Step msg
    = Focus String
    | Dispatch msg


{-| -}
none : Effect msg
none =
    Effect []


{-| -}
batch : List (Effect msg) -> Effect msg
batch effects =
    Effect (List.concatMap (\(Effect steps) -> steps) effects)


{-| Focus the element with the given id. Missing elements are ignored.
-}
focus : String -> Effect msg
focus id =
    Effect [ Focus id ]


{-| Send a message back to your `update`.
-}
dispatch : msg -> Effect msg
dispatch msg =
    Effect [ Dispatch msg ]


{-| Turn an effect into a command. Dispatched messages are delivered before
focus moves, so focus targets rendered by those messages exist when focused.

The first argument wraps the no-op effect sent back after a focus-only effect;
handling it with `perform` again does nothing.

-}
perform : (Effect msg -> msg) -> Effect msg -> Cmd msg
perform toMsg (Effect steps) =
    let
        parts =
            inspect (Effect steps)

        focusCmd =
            if List.isEmpty parts.focus then
                Cmd.none

            else
                parts.focus
                    |> List.map (\id -> Dom.focus id |> Task.onError (\_ -> Task.succeed ()))
                    |> Task.sequence
                    |> Task.perform (\_ -> toMsg none)
    in
    Cmd.batch (List.map (Task.succeed >> Task.perform identity) parts.dispatch ++ [ focusCmd ])


{-| Look inside an effect, for tests.
-}
inspect : Effect msg -> { focus : List String, dispatch : List msg }
inspect (Effect steps) =
    List.foldr
        (\step acc ->
            case step of
                Focus id ->
                    { acc | focus = id :: acc.focus }

                Dispatch msg ->
                    { acc | dispatch = msg :: acc.dispatch }
        )
        { focus = [], dispatch = [] }
        steps
