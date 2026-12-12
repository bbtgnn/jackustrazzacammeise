module Online.Presence exposing
    ( GoneCheck(..)
    , JoinResult(..)
    , Presence
    , armGone
    , checkGone
    , clearWatch
    , idle
    , joinFailStatus
    , joinRetry
    , randomCode
    , stepClosed
    )

{-| Online table-room presence record + policy (host-gone arm/check, join retry).

Distinct from `Domain.Deal` / `Copy` match helpers and `Online.Connection` (network FSM).
Lobby and Table Host/Guest embed `Presence`; HostLink/GuestLink call the policy helpers.

-}

import Online.Connection as Conn exposing (Connection, Event(..), Role(..))
import Process
import Task



-- MODEL


{-| Presence fields that travel Lobby ↔ Host/Guest Table.
-}
type alias Presence =
    { connection : Connection
    , onlineCode : String
    , onlineStatus : String
    , hostRetries : Int
    , remoteHostId : Maybe String
    , hostGoneArmed : Bool
    , hostGoneCheck : Int
    }


idle : Presence
idle =
    { connection = Conn.idle
    , onlineCode = ""
    , onlineStatus = ""
    , hostRetries = 0
    , remoteHostId = Nothing
    , hostGoneArmed = False
    , hostGoneCheck = 0
    }



-- PRESENCE: ARM / CHECK


{-| Guest peer watch: host present → track id + disarm; host missing after known id → arm 5s debounce.
-}
armGone : (Int -> msg) -> Presence -> List Conn.PeerInfo -> ( Presence, Cmd msg )
armGone hostGoneMsg presence peers =
    if Conn.role presence.connection /= Just Guest then
        ( presence, Cmd.none )

    else if Conn.hostPresent peers then
        let
            hid =
                peers
                    |> List.filter (\p -> p.role == Just "host" && not p.sameTab)
                    |> List.head
                    |> Maybe.map .peer
        in
        ( { presence
            | remoteHostId = hid
            , hostGoneArmed = False
            , hostGoneCheck = presence.hostGoneCheck + 1
          }
        , Cmd.none
        )

    else if presence.remoteHostId /= Nothing && not presence.hostGoneArmed then
        let
            token =
                presence.hostGoneCheck + 1
        in
        ( { presence | hostGoneArmed = True, hostGoneCheck = token }
        , Process.sleep 5000 |> Task.perform (\_ -> hostGoneMsg token)
        )

    else
        ( presence, Cmd.none )


type GoneCheck
    = Ignore
    | Disarm Presence
    | Confirmed Presence


{-| After the 5s debounce: stale token → Ignore; host back → Disarm; still gone → Confirmed.
-}
checkGone : Int -> Presence -> GoneCheck
checkGone token presence =
    if token /= presence.hostGoneCheck || not presence.hostGoneArmed then
        Ignore

    else if Conn.hostPresent (Conn.peers presence.connection) then
        Disarm { presence | hostGoneArmed = False }

    else
        Confirmed
            { presence
                | hostGoneArmed = False
                , remoteHostId = Nothing
            }



-- JOIN RETRY


type JoinResult
    = Retry { presence : Presence, seed : Int, code : String, name : String }
    | Fail Presence String


{-| Host "taken" retries (&lt;3) with a new code; otherwise idle + status.
`name` is the display name used for StartJoin / encodeJoin.
-}
joinRetry : Maybe Role -> String -> String -> Int -> Presence -> JoinResult
joinRetry role err name seed0 presence =
    case ( role, err ) of
        ( Just Host, "taken" ) ->
            if presence.hostRetries < 3 then
                let
                    ( code, seed1 ) =
                        randomCode seed0

                    connection =
                        Conn.step (StartJoin Host code name) Conn.idle
                            |> Maybe.withDefault presence.connection
                in
                Retry
                    { presence =
                        { presence
                            | connection = connection
                            , onlineCode = code
                            , onlineStatus = "Mi collego al tavolo…"
                            , hostRetries = presence.hostRetries + 1
                        }
                    , seed = seed1
                    , code = code
                    , name = name
                    }

            else
                Fail
                    { presence
                        | connection = Conn.idle
                        , onlineStatus = "Non riesco a creare il tavolo, riprova tra poco."
                        , hostRetries = 0
                    }
                    "Non riesco a creare il tavolo, riprova tra poco."

        _ ->
            let
                status =
                    joinFailStatus err
            in
            Fail
                { presence
                    | connection = Conn.idle
                    , onlineStatus = status
                    , hostRetries = 0
                }
                status


joinFailStatus : String -> String
joinFailStatus err =
    case err of
        "nohost" ->
            "Nessun tavolo aperto con questo codice. Controlla il codice e che il banco abbia la pagina aperta."

        "taken" ->
            "Codice già in uso, riprova."

        _ ->
            "Non riesco a collegarmi. Controlla la connessione e riprova; se sei su rete mobile, prova col Wi-Fi."


codeAlphabet : String
codeAlphabet =
    "abcdefghjkmnpqrstuvwxyz23456789"


randomCode : Int -> ( String, Int )
randomCode seed0 =
    let
        step : Int -> ( String, Int ) -> ( String, Int )
        step _ ( acc, seed ) =
            let
                n =
                    String.length codeAlphabet

                i =
                    modBy n (abs seed)

                next =
                    seed * 1103515245 + 12345
            in
            ( acc ++ String.slice i (i + 1) codeAlphabet, next )
    in
    List.foldl step ( "", abs seed0 + 1 ) (List.range 1 4)



-- WATCH / CLOSE


{-| Clear host-gone watch fields (bump token so in-flight checks ignore).
-}
clearWatch : Presence -> Presence
clearWatch presence =
    { presence
        | remoteHostId = Nothing
        , hostGoneArmed = False
        , hostGoneCheck = presence.hostGoneCheck + 1
    }


{-| Step connection toward HostGone via HostDeparted or SnapshotClosed; leave unchanged if neither applies.
-}
stepClosed : Presence -> Presence
stepClosed presence =
    case Conn.step HostDeparted presence.connection of
        Just gone ->
            { presence | connection = gone }

        Nothing ->
            case Conn.step SnapshotClosed presence.connection of
                Just gone ->
                    { presence | connection = gone }

                Nothing ->
                    presence
