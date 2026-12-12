/**
 * Thin media port: unlock AudioContext, named SFX presets, buzz/vibrate.
 *
 * mediaCmd JSON (preferred):
 *   { op: "unlock" }
 *   { op: "sfx", k: "<preset>" }
 *   { op: "buzz", ms: number | number[] }
 *
 * Legacy Elm codec (still accepted):
 *   { t: "sfx", k: "<preset>" }
 *   { t: "buzz", ms: number | number[] }
 */
(function (global) {
  var soundOn = true;
  var AC = null;
  var NB = null;

  function soundEnabled() {
    return soundOn;
  }

  function audioInit() {
    if (!soundEnabled()) return;
    try {
      AC = AC || new (global.AudioContext || global.webkitAudioContext)();
      if (AC.resume) AC.resume();
    } catch (e) {
      AC = null;
    }
  }

  function tone(f, d, type, v, when) {
    d = d == null ? 0.08 : d;
    type = type || "square";
    v = v == null ? 0.05 : v;
    when = when || 0;
    if (!AC || !soundEnabled()) return;
    try {
      var t = AC.currentTime + when;
      var o = AC.createOscillator();
      var g = AC.createGain();
      o.type = type;
      o.frequency.setValueAtTime(f, t);
      g.gain.setValueAtTime(v, t);
      g.gain.exponentialRampToValueAtTime(0.0001, t + d);
      o.connect(g).connect(AC.destination);
      o.start(t);
      o.stop(t + d + 0.03);
    } catch (e) {}
  }

  function nt(f, t, d, type, v, f2, vib) {
    type = type || "square";
    v = v == null ? 0.05 : v;
    if (!AC || !soundEnabled()) return;
    try {
      var t0 = AC.currentTime + t;
      var o = AC.createOscillator();
      var g = AC.createGain();
      o.type = type;
      o.frequency.setValueAtTime(f, t0);
      if (f2) o.frequency.exponentialRampToValueAtTime(f2, t0 + d);
      if (vib) {
        var l = AC.createOscillator();
        var lg = AC.createGain();
        l.frequency.value = 7;
        lg.gain.value = f * 0.03;
        l.connect(lg).connect(o.frequency);
        l.start(t0);
        l.stop(t0 + d + 0.05);
      }
      g.gain.setValueAtTime(0.0001, t0);
      g.gain.exponentialRampToValueAtTime(v, t0 + 0.015);
      g.gain.exponentialRampToValueAtTime(0.0001, t0 + d);
      o.connect(g).connect(AC.destination);
      o.start(t0);
      o.stop(t0 + d + 0.05);
    } catch (e) {}
  }

  function drum(k, t, v) {
    v = v == null ? 1 : v;
    if (!AC || !soundEnabled()) return;
    try {
      var t0 = AC.currentTime + t;
      if (k === "k") {
        var o = AC.createOscillator();
        var g = AC.createGain();
        o.type = "sine";
        o.frequency.setValueAtTime(150, t0);
        o.frequency.exponentialRampToValueAtTime(42, t0 + 0.16);
        g.gain.setValueAtTime(0.32 * v, t0);
        g.gain.exponentialRampToValueAtTime(0.0001, t0 + 0.2);
        o.connect(g).connect(AC.destination);
        o.start(t0);
        o.stop(t0 + 0.22);
        return;
      }
      if (!NB) {
        NB = AC.createBuffer(1, AC.sampleRate * 0.5, AC.sampleRate);
        var a = NB.getChannelData(0);
        for (var i = 0; i < a.length; i++) a[i] = Math.random() * 2 - 1;
      }
      var n = AC.createBufferSource();
      var f = AC.createBiquadFilter();
      var g2 = AC.createGain();
      var d = k === "h" ? (v > 1 ? v * 0.1 : 0.05) : 0.14;
      n.buffer = NB;
      f.type = "highpass";
      f.frequency.value = k === "h" ? 7000 : 1500;
      g2.gain.setValueAtTime(k === "h" ? 0.06 : 0.12, t0);
      g2.gain.exponentialRampToValueAtTime(0.0001, t0 + d);
      n.connect(f).connect(g2).connect(AC.destination);
      n.start(t0);
      n.stop(t0 + d + 0.02);
    } catch (e) {}
  }

  var SFX = {
    slap: function () { tone(150, 0.05, "triangle", 0.14); },
    power: function () { tone(660, 0.07); tone(880, 0.09, "square", 0.05, 0.07); },
    block: function () { tone(300, 0.08, "sawtooth"); tone(240, 0.12, "sawtooth", 0.05, 0.08); },
    take: function () { [523, 659, 784, 1046].forEach(function (f, i) { tone(f, 0.09, "square", 0.05, i * 0.07); }); },
    tris: function () { [620, 460, 320, 170].forEach(function (f, i) { tone(f, 0.12, "sawtooth", 0.06, i * 0.09); }); },
    alarm: function () { for (var i = 0; i < 6; i++) tone(i % 2 ? 700 : 960, 0.11, "square", 0.06, i * 0.14); },
    out: function () { tone(220, 0.25, "sawtooth", 0.06); tone(110, 0.35, "sawtooth", 0.06, 0.22); },
    win: function () {
      [[392, 0, 0.16], [523, 0.16, 0.16], [659, 0.32, 0.16], [784, 0.48, 0.32], [659, 0.8, 0.14], [784, 0.94, 0.6]].forEach(function (x) {
        nt(x[0], x[1], x[2], "square", 0.05); nt(x[0] / 2, x[1], x[2], "triangle", 0.05);
      });
      drum("k", 0); drum("k", 0.48); drum("s", 0.8); drum("k", 0.94);
    },
    jack: function () {
      [1046, 1318, 1568, 2093, 2637, 3136].forEach(function (f, i) { nt(f, i * 0.06, 0.14, "triangle", 0.05); });
      [1568, 1976, 2349].forEach(function (f) { nt(f, 0.42, 0.5, "sine", 0.035); });
      drum("h", 0.42, 0.4);
    },
    aura: function () {
      nt(196, 0, 0.45, "sawtooth", 0.035, 880);
      [523, 659, 784, 1046].forEach(function (f, i) { nt(f, 0.38 + i * 0.06, 0.18, "square", 0.035); });
    },
    sh_culo: function () {
      [[392, 0, 0.22], [370, 0.24, 0.22], [349, 0.48, 0.22], [330, 0.72, 0.7]].forEach(function (x, i) {
        nt(x[0], x[1], x[2], "sawtooth", 0.06, i === 3 ? 290 : x[0] * 0.96, i === 3);
      });
      drum("s", 0.72);
    },
    sh_papi: function () {
      drum("k", 0); drum("h", 0.12); drum("k", 0.24); drum("h", 0.36);
      [[523, 659, 784], [587, 740, 880]].forEach(function (ch, k) {
        ch.forEach(function (f) { nt(f, k * 0.24, 0.16, "square", 0.035); });
      });
      nt(98, 0, 0.5, "sawtooth", 0.05, 65);
    },
    sh_mama: function () {
      nt(650, 0, 0.2, "sine", 0.09, 1500); nt(800, 0.3, 0.5, "sine", 0.09, 1650); nt(1650, 0.8, 0.25, "sine", 0.07, 600);
      drum("s", 0); drum("s", 0.3);
    },
    sh_dead: function () {
      [[220, 262, 330], [208, 247, 311], [196, 233, 294]].forEach(function (ch, k) {
        ch.forEach(function (f) { nt(f, k * 0.38, 0.36, "square", 0.022); });
      });
      nt(880, 0.05, 1.3, "sine", 0.05, 330, true); drum("k", 0); drum("k", 0.76);
    }
  };

  function buzz(ms) {
    try {
      if (typeof ms === "number" || Array.isArray(ms)) global.navigator.vibrate && global.navigator.vibrate(ms);
    } catch (e) {}
  }

  function playSfx(k) {
    if (!k || !SFX[k]) return;
    audioInit();
    SFX[k]();
  }

  /**
   * Handles unlock / sfx / buzz only. Returns true if consumed.
   */
  function handleMediaCmd(e) {
    if (!e || typeof e !== "object") return false;
    var op = e.op;
    if (!op && e.t === "sfx") op = "sfx";
    if (!op && e.t === "buzz") op = "buzz";
    if (op === "unlock") {
      audioInit();
      return true;
    }
    if (op === "sfx") {
      playSfx(e.k);
      return true;
    }
    if (op === "buzz") {
      buzz(e.ms);
      return true;
    }
    return false;
  }

  global.JuscAudioPort = {
    handleMediaCmd: handleMediaCmd,
    audioInit: audioInit,
    playSfx: playSfx,
    buzz: buzz,
    setSoundEnabled: function (on) {
      soundOn = !!on;
    }
  };
})(typeof window !== "undefined" ? window : globalThis);