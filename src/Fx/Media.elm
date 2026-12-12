module Fx.Media exposing
    ( decoder
    , encode
    , gateSound
    , mediaCmds
    )

{-| FX sound gate + port-bound media codec.
-}

import Fx exposing (Buzz(..), Fx(..))
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode



-- Sound gate / media


gateSound : Bool -> List Fx -> List Fx
gateSound sound events =
    if sound then
        events

    else
        List.filter
            (\fx ->
                case fx of
                    Sfx _ ->
                        False

                    Buzz _ ->
                        False

                    _ ->
                        True
            )
            events


{-| Port-bound media: unlock/sfx/buzz only. Toast/shout/take/jackpot visuals stay in Elm.
-}
mediaCmds : List Fx -> List Encode.Value
mediaCmds events =
    List.filterMap
        (\fx ->
            case fx of
                Sfx _ ->
                    Just (encode fx)

                Buzz _ ->
                    Just (encode fx)

                Toast _ ->
                    Nothing

                Shout _ ->
                    Nothing

                Take _ ->
                    Nothing
        )
        events



-- Codec


encode : Fx -> Encode.Value
encode fx =
    case fx of
        Sfx k ->
            Encode.object
                [ ( "t", Encode.string "sfx" )
                , ( "k", Encode.string k )
                ]

        Buzz (BuzzMs ms) ->
            Encode.object
                [ ( "t", Encode.string "buzz" )
                , ( "ms", Encode.int ms )
                ]

        Buzz (BuzzPattern ms) ->
            Encode.object
                [ ( "t", Encode.string "buzz" )
                , ( "ms", Encode.list Encode.int ms )
                ]

        Toast t ->
            Encode.object
                [ ( "t", Encode.string "toast" )
                , ( "b", Encode.string t.big )
                , ( "s", Encode.string t.sub )
                ]

        Shout w ->
            Encode.object
                [ ( "t", Encode.string "shout" )
                , ( "w", Encode.string w )
                ]

        Take t ->
            Encode.object
                [ ( "t", Encode.string "take" )
                , ( "o", Encode.int t.owner )
                , ( "n", Encode.int t.n )
                , ( "big", Encode.int t.big )
                ]


decoder : Decoder Fx
decoder =
    Decode.field "t" Decode.string
        |> Decode.andThen
            (\t ->
                case t of
                    "sfx" ->
                        Decode.map Sfx (Decode.field "k" Decode.string)

                    "buzz" ->
                        Decode.field "ms" buzzDecoder

                    "toast" ->
                        Decode.map2 (\b s -> Toast { big = b, sub = s })
                            (Decode.field "b" Decode.string)
                            (Decode.oneOf [ Decode.field "s" Decode.string, Decode.succeed "" ])

                    "shout" ->
                        Decode.map Shout (Decode.field "w" Decode.string)

                    "take" ->
                        Decode.map3
                            (\o n big -> Take { owner = o, n = n, big = big })
                            (Decode.field "o" Decode.int)
                            (Decode.field "n" Decode.int)
                            (Decode.oneOf [ Decode.field "big" Decode.int, Decode.succeed 0 ])

                    _ ->
                        Decode.fail ("unknown media t: " ++ t)
            )


buzzDecoder : Decoder Fx
buzzDecoder =
    Decode.oneOf
        [ Decode.map (Buzz << BuzzMs) Decode.int
        , Decode.map (Buzz << BuzzPattern) (Decode.list Decode.int)
        ]
