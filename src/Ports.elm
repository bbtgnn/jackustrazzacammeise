port module Ports exposing
    ( mediaCmd
    , peerCmd
    , peerSub
    , settingsLoad
    , settingsLoaded
    , settingsSave
    )

{-| Peer (Table wire via PeerRoom), Media (FX), and settings storage.

JS counterparts:

  - `peerCmd` / `peerSub` → `public/ports/peer.js` (`JuscPeerRoom`)
  - `mediaCmd` → `public/ports/media.js` (`JuscAudioPort`)
  - `settingsSave` / `settingsLoad` / `settingsLoaded` → `public/ports/settings.js`

`peerCmd` ops: join/leave/presence/emit; `peerSub` events: joined/error/peers/st/act/left.
HostDeparted comes from PeersChanged debounce in Elm (JS does not emit host-gone).

-}

import Json.Encode as Encode



-- Peer (online Table)


port peerCmd : Encode.Value -> Cmd msg


port peerSub : (Encode.Value -> msg) -> Sub msg



-- Media (sound / vibrate)


port mediaCmd : Encode.Value -> Cmd msg



-- Settings storage


port settingsSave : Encode.Value -> Cmd msg


port settingsLoad : () -> Cmd msg


port settingsLoaded : (Encode.Value -> msg) -> Sub msg
