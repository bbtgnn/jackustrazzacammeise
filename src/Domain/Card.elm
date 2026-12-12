module Domain.Card exposing
    ( Card
    , buildDeck
    , claimLeftFor
    , isRedJ
    , isTrisRank
    , kval
    , powerName
    )

{-| Card type + oracle deck / predicates.
-}


type alias Card =
    { id : Int
    , rank : String
    , suit : String
    , special : Bool
    }



-- Constants (oracle)


suits : List String
suits =
    [ "♠", "♥", "♦", "♣" ]


ranks : List String
ranks =
    [ "A", "2", "3", "4", "5", "6", "7", "8", "9", "10", "J", "Q", "K" ]


trisRanks : List String
trisRanks =
    [ "4", "5", "6", "7", "8", "9", "10", "J", "Q" ]


powerName : String -> Maybe String
powerName r =
    case r of
        "A" ->
            Just "Asso"

        "2" ->
            Just "Due"

        "3" ->
            Just "Tre"

        "K" ->
            Just "K"

        _ ->
            Nothing


claimLeftFor : String -> Maybe Int
claimLeftFor r =
    case r of
        "A" ->
            Just 1

        "2" ->
            Just 2

        "3" ->
            Just 3

        "K" ->
            Nothing

        _ ->
            Nothing


kval : Card -> Int
kval c =
    if c.rank == "J" then
        11

    else
        String.toInt c.rank |> Maybe.withDefault 0


isRedJ : Card -> Bool
isRedJ c =
    c.rank == "J" && (c.suit == "♥" || c.suit == "♦")


isTrisRank : String -> Bool
isTrisRank r =
    List.member r trisRanks



-- Deck


{-| Unshuffled oracle deck: 2× Scala40 + baffi J♦ + 4 JK (1 speciale) + 2 RG = 110.
-}
buildDeck : List Card
buildDeck =
    let
        scala40 : Int -> ( Int, List Card )
        scala40 startId =
            List.foldl
                (\copy ( id, acc ) ->
                    List.foldl
                        (\s ( id2, acc2 ) ->
                            List.foldl
                                (\r ( id3, acc3 ) ->
                                    let
                                        sp =
                                            copy == 0 && r == "J" && s == "♦"
                                    in
                                    ( id3 + 1, acc3 ++ [ { id = id3, rank = r, suit = s, special = sp } ] )
                                )
                                ( id2, acc2 )
                                ranks
                        )
                        ( id, acc )
                        suits
                )
                ( startId, [] )
                [ 0, 1 ]

        ( afterScala, scalaCards ) =
            scala40 0

        ( afterJk, jkCards ) =
            List.foldl
                (\k ( id, acc ) ->
                    ( id + 1, acc ++ [ { id = id, rank = "JK", suit = "", special = k == 0 } ] )
                )
                ( afterScala, [] )
                (List.range 0 3)

        ( _, rgCards ) =
            List.foldl
                (\_ ( id, acc ) ->
                    ( id + 1, acc ++ [ { id = id, rank = "RG", suit = "", special = False } ] )
                )
                ( afterJk, [] )
                (List.range 0 1)
    in
    scalaCards ++ jkCards ++ rgCards
