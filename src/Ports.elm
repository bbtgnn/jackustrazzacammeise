port module Ports exposing
    ( mediaCmd
    , mediaSub
    , peerCmd
    , peerSub
    , settingsLoad
    , settingsLoaded
    , settingsSave
    )

{-| Port stubs for Peer (Table wire), Media (FX), and settings storage.
Wired later; empty subscriptions / no-op Cmds are fine for the shell.
-}

import Json.Encode as Encode



-- Peer (online Table)


port peerCmd : Encode.Value -> Cmd msg


port peerSub : (Encode.Value -> msg) -> Sub msg



-- Media (sound / vibrate)


port mediaCmd : Encode.Value -> Cmd msg


port mediaSub : (Encode.Value -> msg) -> Sub msg



-- Settings storage


port settingsSave : Encode.Value -> Cmd msg


port settingsLoad : () -> Cmd msg


port settingsLoaded : (Encode.Value -> msg) -> Sub msg
