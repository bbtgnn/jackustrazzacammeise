module Domain.DealTest exposing (tests)

import Domain.Deal as Deal
import Domain.Match as Match
import Expect
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Domain.Deal startMatch / shuffle"
        [ startMatchTests
        ]


startMatchTests : Test
startMatchTests =
    describe "startMatch"
        [ test "deals with cpu flags and dealer next seat" <|
            \_ ->
                let
                    m =
                        Deal.startMatch
                            { names = [ "Tu", "Nico" ]
                            , cpus = [ False, True ]
                            , dealer = 0
                            , deck = Match.buildDeck
                            , minSeconds = Nothing
                            }

                    seats =
                        Match.seats m
                in
                Expect.all
                    [ \_ -> Expect.equal [ False, True ] (List.map .cpu seats)
                    , \_ -> Expect.equal [ "Tu", "Nico" ] (List.map .name seats)
                    , \_ -> Expect.equal 1 (Match.nextSeat m)
                    , \_ -> Expect.equal 480 (Match.timerSet m)
                    ]
                    ()
        , test "minSeconds override sets timerSet" <|
            \_ ->
                let
                    m =
                        Deal.startMatch
                            { names = [ "A", "B" ]
                            , cpus = [ False, True ]
                            , dealer = 0
                            , deck = Match.buildDeck
                            , minSeconds = Just 12
                            }
                in
                Expect.equal 720 (Match.timerSet m)
        ]
