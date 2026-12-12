module Local.Settings exposing
    ( PlayerSetup
    , Settings
    , Speed(..)
    , clampRoster
    , cpuNames
    , decoder
    , defaults
    , encode
    , speedFromString
    , speedToString
    )

{-| Setup persistence codec for oracle KEY `jusc-setup-v1`.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


type Speed
    = Slow
    | Norm
    | Fast


type alias PlayerSetup =
    { name : String
    , cpu : Bool
    }


type alias Settings =
    { players : List PlayerSetup
    , speed : Speed
    , tk : Speed
    , auto : Bool
    , sound : Bool
    , min : Maybe Int
    , mode : String
    , oname : String
    }


cpuNames : List String
cpuNames =
    [ "Nico", "Mimmo", "Tonia", "Peppe", "Rosa", "Vito", "Lella", "Cosimo", "Sabino", "Titina" ]


defaults : Settings
defaults =
    { players =
        { name = "Tu", cpu = False }
            :: List.map (\n -> { name = n, cpu = True }) (List.take 4 cpuNames)
    , speed = Norm
    , tk = Norm
    , auto = False
    , sound = True
    , min = Nothing
    , mode = "local"
    , oname = ""
    }


speedToString : Speed -> String
speedToString s =
    case s of
        Slow ->
            "slow"

        Norm ->
            "norm"

        Fast ->
            "fast"


speedFromString : String -> Speed
speedFromString s =
    case s of
        "slow" ->
            Slow

        "fast" ->
            Fast

        _ ->
            Norm


encode : Settings -> Encode.Value
encode s =
    Encode.object
        [ ( "n", Encode.int (List.length s.players) )
        , ( "players"
          , Encode.list
                (\p ->
                    Encode.object
                        [ ( "name", Encode.string p.name )
                        , ( "cpu", Encode.bool p.cpu )
                        ]
                )
                s.players
          )
        , ( "min"
          , case s.min of
                Just m ->
                    Encode.int m

                Nothing ->
                    Encode.null
          )
        , ( "speed", Encode.string (speedToString s.speed) )
        , ( "auto"
          , Encode.string
                (if s.auto then
                    "1"

                 else
                    "0"
                )
          )
        , ( "sound"
          , Encode.string
                (if s.sound then
                    "1"

                 else
                    "0"
                )
          )
        , ( "tk", Encode.string (speedToString s.tk) )
        , ( "mode", Encode.string s.mode )
        , ( "oname", Encode.string s.oname )
        ]


decoder : Decoder Settings
decoder =
    Decode.map8
        (\players speed tk auto sound min mode oname ->
            { players = players
            , speed = speed
            , tk = tk
            , auto = auto
            , sound = sound
            , min = min
            , mode = mode
            , oname = oname
            }
        )
        (Decode.field "players" (Decode.list playerDecoder))
        (Decode.field "speed" speedDecoder)
        (Decode.oneOf [ Decode.field "tk" speedDecoder, Decode.succeed Norm ])
        (Decode.oneOf [ Decode.field "auto" flagDecoder, Decode.succeed False ])
        (Decode.oneOf [ Decode.field "sound" flagDecoder, Decode.succeed True ])
        (Decode.oneOf [ Decode.field "min" (Decode.nullable Decode.int), Decode.succeed Nothing ])
        (Decode.oneOf [ Decode.field "mode" Decode.string, Decode.succeed "local" ])
        (Decode.oneOf [ Decode.field "oname" Decode.string, Decode.succeed "" ])


playerDecoder : Decoder PlayerSetup
playerDecoder =
    Decode.map2 PlayerSetup
        (Decode.field "name" Decode.string)
        (Decode.field "cpu" Decode.bool)


speedDecoder : Decoder Speed
speedDecoder =
    Decode.map speedFromString Decode.string


flagDecoder : Decoder Bool
flagDecoder =
    Decode.oneOf
        [ Decode.bool
        , Decode.string
            |> Decode.andThen
                (\s ->
                    Decode.succeed (s == "1" || s == "true")
                )
        , Decode.int
            |> Decode.map (\n -> n /= 0)
        ]


clampRoster : Int -> Settings -> Settings
clampRoster n s =
    let
        target =
            clamp 2 10 n

        trimmed =
            List.take target s.players

        used =
            List.map .name trimmed

        extras =
            List.filter (\name -> not (List.member name used)) cpuNames
                ++ List.map (\i -> "CPU " ++ String.fromInt i) (List.range 1 10)

        needed =
            target - List.length trimmed

        added =
            List.take needed extras
                |> List.map (\name -> { name = name, cpu = True })
    in
    { s | players = trimmed ++ added }
