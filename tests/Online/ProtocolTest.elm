module Online.ProtocolTest exposing (tests)

import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Online.Protocol as Protocol exposing (Action(..), FxEvent(..), Snapshot)
import Test exposing (Test, describe, test)


sampleSnapshot : Snapshot
sampleSnapshot =
    { closed = False
    , e = "abc123"
    , s = 7
    , tk = "norm"
    , pl =
        [ { n = "Host", c = 12, cpu = False, pe = Just "peer-host", au = False }
        , { n = "Guest", c = 11, cpu = False, pe = Just "peer-guest", au = True }
        ]
    , top = [ { id = 1, r = "A", suit = "S", sp = False } ]
    , cn = 3
    , bu = 0
    , cl = "Asso"
    , hot = True
    , bd = [ "prende", "" ]
    , lg = [ "Host gioca Asso.", "Guest aspetta." ]
    , tu = 0
    , w = 1
    , ws = "Paghi Asso di Host"
    , tl = 120.5
    , x = 1
    , te = False
    , ph = "play"
    , ov = False
    , pa = False
    , pz = ""
    , pi = -1
    , md = False
    , pr = Nothing
    , cd = Just { k = "w3", ms = 4000, s = 1 }
    , go = Nothing
    , fx = [ Sfx "slap", Buzz 40 ]
    }


tests : Test
tests =
    describe "Online.Protocol (oracle st/act wire)"
        [ test "Snapshot encode → decode round-trip preserves makeView fields" <|
            \_ ->
                case Decode.decodeValue Protocol.decodeSnapshot (Protocol.encodeSnapshot sampleSnapshot) of
                    Ok decoded ->
                        Expect.equal sampleSnapshot decoded

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        , test "closed Snapshot decodes from {closed:1}" <|
            \_ ->
                let
                    raw =
                        Encode.object [ ( "closed", Encode.int 1 ) ]
                in
                case Decode.decodeValue Protocol.decodeSnapshot raw of
                    Ok snap ->
                        Expect.equal True snap.closed

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        , test "act payloads round-trip for hi/tap/pick/reg/swap/done/pause/resume/auto" <|
            \_ ->
                let
                    acts =
                        [ Hi
                        , Tap 4
                        , Pick 2
                        , Reg 1
                        , Swap 0 3
                        , Done
                        , Pause
                        , Resume
                        , Auto True
                        ]

                    roundTrip a =
                        Decode.decodeValue Protocol.decodeAction (Protocol.encodeAction a)
                in
                Expect.all
                    (List.map
                        (\a _ ->
                            case roundTrip a of
                                Ok got ->
                                    Expect.equal a got

                                Err err ->
                                    Expect.fail (Decode.errorToString err)
                        )
                        acts
                    )
                    ()
        , test "trimSnapshot shrinks lg and drops sfx when JSON longer than ~3800" <|
            \_ ->
                let
                    fat =
                        { sampleSnapshot
                            | lg =
                                List.repeat 40 "questa riga di log è volutamente lunga per spingere il payload oltre la soglia di trim del wire oracle"
                            , fx =
                                List.concat
                                    (List.repeat 80
                                        [ Sfx "slap"
                                        , Toast "Tris!" "carte bruciate"
                                        , Buzz 20
                                        ]
                                    )
                        }

                    before =
                        String.length (Encode.encode 0 (Protocol.encodeSnapshot fat))

                    trimmed =
                        Protocol.trimSnapshot fat

                    after =
                        String.length (Encode.encode 0 (Protocol.encodeSnapshot trimmed))
                in
                Expect.all
                    [ \_ -> Expect.greaterThan Protocol.maxWireBytes before
                    , \_ -> Expect.atMost 1 (List.length trimmed.lg)
                    , \_ ->
                        Expect.equal True
                            (List.all
                                (\fx ->
                                    case fx of
                                        Sfx _ ->
                                            False

                                        _ ->
                                            True
                                )
                                trimmed.fx
                            )
                    , \_ -> Expect.atMost 3 (List.length trimmed.fx)
                    , \_ -> Expect.atMost Protocol.maxWireBytes after
                    ]
                    ()
        , test "trimSnapshot leaves small Snapshot unchanged" <|
            \_ ->
                Expect.equal sampleSnapshot (Protocol.trimSnapshot sampleSnapshot)
        ]
