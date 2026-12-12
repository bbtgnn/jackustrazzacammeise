module Online.FxWire exposing
    ( fromLocal
    , fromProtocol
    )

import Fx
import Online.Protocol as Protocol exposing (FxEvent(..))


fromLocal : List Fx.Fx -> List FxEvent
fromLocal =
    List.filterMap
        (\fx ->
            case fx of
                Fx.Sfx k ->
                    Just (Sfx k)

                Fx.Buzz (Fx.BuzzMs ms) ->
                    Just (Buzz ms)

                Fx.Buzz (Fx.BuzzPattern _) ->
                    Just (Buzz 40)

                Fx.Toast t ->
                    Just (Toast t.big t.sub)

                Fx.Shout w ->
                    Just (Shout w)

                Fx.Take t ->
                    Just (Take t.owner t.n t.big)
        )


fromProtocol : List Protocol.FxEvent -> List Fx.Fx
fromProtocol =
    List.filterMap
        (\fx ->
            case fx of
                Protocol.Sfx k ->
                    Just (Fx.Sfx k)

                Protocol.Buzz ms ->
                    Just (Fx.Buzz (Fx.BuzzMs ms))

                Protocol.Toast b s ->
                    Just (Fx.Toast { big = b, sub = s })

                Protocol.Shout w ->
                    Just (Fx.Shout w)

                Protocol.Take o n big ->
                    Just (Fx.Take { owner = o, n = n, big = big })

                Protocol.UnknownFx _ ->
                    Nothing
        )
