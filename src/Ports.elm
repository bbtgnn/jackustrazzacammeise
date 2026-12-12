port module Ports exposing
    ( mediaCmd
    , mediaSub
    , peerCmd
    , peerSub
    , settingsLoad
    , settingsLoaded
    , settingsSave
    )

{-| Peer (Table wire via PeerRoom), Media (FX), and settings storage.
`peerCmd` ops: join/leave/presence/emit; `peerSub` events: joined/error/peers/st/act/left.
`host-gone` decode retained in Elm as inert compat; JS no longer emits it (HostDeparted from PeersChanged debounce).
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
