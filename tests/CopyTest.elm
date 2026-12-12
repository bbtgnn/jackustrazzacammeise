module CopyTest exposing (tests)

import Copy
import Domain.Deal as Deal
import Domain.Match as Match
import Expect
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Copy format / claim / AFK"
        [ formatTests
        , afkCopyTests
        ]


formatTests : Test
formatTests =
    describe "format helpers"
        [ test "formatTimer mm:ss" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal "10:00" (Copy.formatTimer 600)
                    , \_ -> Expect.equal "0:05" (Copy.formatTimer 5)
                    , \_ -> Expect.equal "0:00" (Copy.formatTimer 0)
                    ]
                    ()
        , test "claimBanner empty when calm play" <|
            \_ ->
                Expect.equal "" (Copy.claimBanner humanCpuMatch)
        ]


afkCopyTests : Test
afkCopyTests =
    describe "AFK copy / fraction (oracle parity)"
        [ test "afkWaitLog names the waiting seat" <|
            \_ ->
                Expect.equal
                    "Tu: 10 secondi finiti, scarto automatico."
                    (Copy.afkWaitLog "Tu")
        , test "afkPromptLog names the choosing seat" <|
            \_ ->
                Expect.equal
                    "Nico: 10 secondi finiti, scelta automatica."
                    (Copy.afkPromptLog "Nico")
        , test "afkFraction is remaining/total clamped 0..1" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.within (Expect.Absolute 0.001) 1 (Copy.afkFraction 10000 10000)
                    , \_ -> Expect.within (Expect.Absolute 0.001) 0.5 (Copy.afkFraction 5000 10000)
                    , \_ -> Expect.within (Expect.Absolute 0.001) 0 (Copy.afkFraction 0 10000)
                    , \_ -> Expect.within (Expect.Absolute 0.001) 0 (Copy.afkFraction -100 10000)
                    ]
                    ()
        ]


humanCpuMatch : Match.Match
humanCpuMatch =
    Deal.startMatch
        { names = [ "Tu", "CPU" ]
        , cpus = [ False, True ]
        , dealer = 0
        , deck = Match.buildDeck
        , minSeconds = Nothing
        }
