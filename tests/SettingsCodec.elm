module SettingsCodec exposing (tests)

import Expect
import Json.Decode as Decode
import Local.Settings as Settings exposing (Speed(..))
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Local.Settings codec (jusc-setup-v1)"
        [ test "defaults match oracle starter roster shape" <|
            \_ ->
                let
                    s =
                        Settings.defaults
                in
                Expect.all
                    [ \_ -> Expect.equal 5 (List.length s.players)
                    , \_ -> Expect.equal (Just False) (List.head s.players |> Maybe.map .cpu)
                    , \_ -> Expect.equal Norm s.speed
                    , \_ -> Expect.equal Norm s.tk
                    , \_ -> Expect.equal False s.auto
                    , \_ -> Expect.equal True s.sound
                    , \_ -> Expect.equal Nothing s.min
                    ]
                    ()
        , test "encode → decode round-trip preserves roster, speed, flags" <|
            \_ ->
                let
                    original =
                        { players =
                            [ { name = "Tu", cpu = False }
                            , { name = "Nico", cpu = True }
                            , { name = "Mimmo", cpu = True }
                            ]
                        , speed = Fast
                        , tk = Slow
                        , auto = True
                        , sound = False
                        , min = Just 8
                        , mode = "local"
                        , oname = "Giò"
                        }

                    encoded =
                        Settings.encode original
                in
                case Decode.decodeValue Settings.decoder encoded of
                    Ok decoded ->
                        Expect.equal original decoded

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        , test "decode oracle-shaped JSON with string auto/sound flags" <|
            \_ ->
                let
                    raw =
                        """{"n":3,"players":[{"name":"Tu","cpu":false},{"name":"Nico","cpu":true},{"name":"Mimmo","cpu":true}],"min":null,"speed":"norm","auto":"0","sound":"1","tk":"fast","mode":"local","oname":""}"""
                in
                case Decode.decodeString Settings.decoder raw of
                    Ok s ->
                        Expect.all
                            [ \_ -> Expect.equal 3 (List.length s.players)
                            , \_ -> Expect.equal Norm s.speed
                            , \_ -> Expect.equal Fast s.tk
                            , \_ -> Expect.equal False s.auto
                            , \_ -> Expect.equal True s.sound
                            , \_ -> Expect.equal Nothing s.min
                            ]
                            ()

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        , test "clampRoster keeps seats between 2 and 10" <|
            \_ ->
                let
                    s =
                        Settings.defaults
                in
                Expect.all
                    [ \_ -> Expect.equal 2 (List.length (Settings.clampRoster 1 s).players)
                    , \_ -> Expect.equal 10 (List.length (Settings.clampRoster 99 s).players)
                    , \_ -> Expect.equal 7 (List.length (Settings.clampRoster 7 s).players)
                    ]
                    ()
        ]
