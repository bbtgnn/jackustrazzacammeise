/**
 * Elm boot + settings localStorage + port attach (peer / media).
 * Peer transport: peer.js (JuscPeerRoom). Media: media.js (JuscAudioPort).
 */
(function () {
  var audio = window.JuscAudioPort;
  var KEY = "jusc-setup-v1";

  var app = Elm.Main.init({
    node: document.getElementById("app"),
    flags: { reducedMotion: matchMedia("(prefers-reduced-motion: reduce)").matches }
  });
  window.JuscPeerRoom.attachPeerPorts(app);
  if (app.ports) {
    if (app.ports.mediaCmd) {
      app.ports.mediaCmd.subscribe(function (e) {
        if (e) audio.handleMediaCmd(e);
      });
    }
    if (app.ports.settingsSave) {
      app.ports.settingsSave.subscribe(function (value) {
        try {
          localStorage.setItem(KEY, JSON.stringify(value));
        } catch (e) {}
      });
    }
    if (app.ports.settingsLoad) {
      app.ports.settingsLoad.subscribe(function () {
        var raw = null;
        try {
          raw = localStorage.getItem(KEY);
        } catch (e) {}
        var parsed = null;
        if (raw) {
          try {
            parsed = JSON.parse(raw);
          } catch (e) {}
        }
        if (app.ports.settingsLoaded) {
          app.ports.settingsLoaded.send(parsed && typeof parsed === "object" ? parsed : {});
        }
      });
    }
  }
  document.addEventListener("pointerdown", function () { audio.audioInit(); }, { once: true });
})();
