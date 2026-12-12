/**
 * PeerRoom (PeerJS) behind Elm peerCmd / peerSub ports.
 */
(function (global) {
  var PREFIX = "jusc-ucs-";
  var ICE = {
    iceServers: [
      { urls: "stun:stun.l.google.com:19302" },
      { urls: "stun:stun1.l.google.com:19302" },
      { urls: "stun:global.stun.twilio.com:3478" }
    ]
  };

  var PeerRoom = {
    join: function (code, isHost) {
      return new Promise(function (res, rej) {
        var Peer = global.Peer;
        if (!Peer) {
          rej({ code: "network" });
          return;
        }
        var peer;
        try {
          peer = isHost ? new Peer(PREFIX + code, { config: ICE }) : new Peer({ config: ICE });
        } catch (e) {
          rej({ code: "network" });
          return;
        }
        var done = false;
        var me = null;
        var hostConn = null;
        var pres = {};
        var open = true;
        var lis = {};
        var plis = [];
        var conns = new Map();
        var peersMap = new Map();
        var fail = function (c) {
          if (done) return;
          done = true;
          open = false;
          try { peer.destroy(); } catch (e) {}
          rej({ code: c });
        };
        var snap = function () { return Array.from(peersMap.values()); };
        var mk = function (id, pr) {
          return Object.freeze({
            peer: id,
            presence: Object.freeze(pr && typeof pr === "object" ? Object.assign({}, pr) : {}),
            sameTab: id === me,
            isMe: id === me,
            kind: "viewer",
            by: null,
            guest: false,
            updatedAt: Date.now()
          });
        };
        var fire = function (j, l, u) {
          var ch = { peers: snap(), joined: j, left: l, updated: u };
          plis.forEach(function (f) {
            try { f(ch); } catch (e) { console.error(e); }
          });
        };
        var deliver = function (topic, data, from) {
          (lis[topic] || []).slice().forEach(function (f) {
            try {
              f({
                topic: topic,
                data: data,
                peer: from,
                isMe: from === me,
                sameTab: from === me,
                kind: "viewer",
                by: null,
                guest: false
              });
            } catch (e) {
              console.error(e);
            }
          });
        };
        var sendAll = function (msg, except) {
          conns.forEach(function (c, id) {
            if (id !== except && c.open) {
              try { c.send(msg); } catch (e) {}
            }
          });
        };
        var listMsg = function () {
          return { t: "peers", list: snap().map(function (p) { return [p.peer, p.presence]; }) };
        };
        function setList(list) {
          var old = peersMap;
          var nm = new Map();
          var j = [];
          var u = [];
          var l = [];
          list.forEach(function (x) {
            if (!Array.isArray(x) || typeof x[0] !== "string") return;
            var id = x[0];
            var o = old.get(id);
            var p =
              o && JSON.stringify(o.presence) === JSON.stringify(x[1] || {})
                ? o
                : mk(id, x[1]);
            nm.set(id, p);
            if (!o) j.push(p);
            else if (o !== p) u.push(p);
          });
          if (me && !nm.has(me)) nm.set(me, old.get(me) || mk(me, pres));
          old.forEach(function (p, id) {
            if (!nm.has(id)) l.push(p);
          });
          peersMap = nm;
          if (j.length || l.length || u.length) fire(j, l, u);
        }
        function onHostData(from, d) {
          if (!d || typeof d !== "object") return;
          if (d.t === "pres" && d.presence && typeof d.presence === "object") {
            var ex = peersMap.has(from);
            var p = mk(from, d.presence);
            peersMap.set(from, p);
            fire(ex ? [] : [p], [], ex ? [p] : []);
            sendAll(listMsg());
          } else if (d.t === "ev" && typeof d.topic === "string") {
            deliver(d.topic, d.data, from);
            if (d.topic !== "act") sendAll({ t: "ev", topic: d.topic, data: d.data, from: from }, from);
          }
        }
        function onGuestData(d) {
          if (!d || typeof d !== "object") return;
          if (d.t === "peers" && Array.isArray(d.list)) setList(d.list);
          else if (d.t === "ev" && typeof d.topic === "string") {
            deliver(d.topic, d.data, typeof d.from === "string" ? d.from : PREFIX + code);
          }
        }
        var api = {
          name: code,
          emit: async function (topic, data) {
            if (isHost) {
              deliver(topic, data, me);
              sendAll({ t: "ev", topic: topic, data: data, from: me });
            } else {
              if (hostConn && hostConn.open) {
                try { hostConn.send({ t: "ev", topic: topic, data: data }); } catch (e) {}
              }
              deliver(topic, data, me);
            }
          },
          on: function (t, f) {
            (lis[t] = lis[t] || []).push(f);
            return function () {
              lis[t] = (lis[t] || []).filter(function (x) { return x !== f; });
            };
          },
          presence: async function (p) {
            Object.assign(pres, p);
            var mp = mk(me, pres);
            peersMap.set(me, mp);
            if (isHost) {
              fire([], [], [mp]);
              sendAll(listMsg());
            } else if (hostConn && hostConn.open) {
              try { hostConn.send({ t: "pres", presence: pres }); } catch (e) {}
            }
          },
          peers: function () { return snap(); },
          onPeers: function (f) {
            plis.push(f);
            setTimeout(function () {
              f({ peers: snap(), joined: snap(), left: [], updated: [] });
            }, 0);
            return function () {
              var k = plis.indexOf(f);
              if (k >= 0) plis.splice(k, 1);
            };
          },
          leave: async function () {
            open = false;
            try { peer.destroy(); } catch (e) {}
          },
          connected: function () { return !!(peer && !peer.disconnected); }
        };
        var giveUp = setTimeout(function () { fail("network"); }, 20000);
        peer.on("open", function (id) {
          me = id;
          peersMap.set(me, mk(me, pres));
          if (isHost) {
            clearTimeout(giveUp);
            done = true;
            res(api);
            return;
          }
          hostConn = peer.connect(PREFIX + code, { reliable: true, serialization: "json" });
          hostConn.on("open", function () {
            clearTimeout(giveUp);
            if (done) return;
            done = true;
            res(api);
          });
          hostConn.on("data", onGuestData);
          hostConn.on("close", function () {
            if (!open) return;
            var hp = peersMap.get(PREFIX + code);
            var mine = peersMap.get(me);
            peersMap = new Map([[me, mine]]);
            fire([], hp ? [hp] : [], []);
          });
          hostConn.on("error", function () {});
        });
        peer.on("error", function (e) {
          var t = e && e.type;
          if (!done) {
            fail(t === "unavailable-id" ? "taken" : t === "peer-unavailable" ? "nohost" : "network");
          }
        });
        peer.on("disconnected", function () {
          if (open) {
            try { peer.reconnect(); } catch (e) {}
          }
        });
        if (isHost) {
          peer.on("connection", function (c) {
            c.on("open", function () {
              conns.set(c.peer, c);
              if (!peersMap.has(c.peer)) {
                var p = mk(c.peer, {});
                peersMap.set(c.peer, p);
                fire([p], [], []);
              }
              try { c.send(listMsg()); } catch (e) {}
            });
            c.on("data", function (d) { onHostData(c.peer, d); });
            c.on("close", function () {
              conns.delete(c.peer);
              var p = peersMap.get(c.peer);
              if (p) {
                peersMap.delete(c.peer);
                fire([], [p], []);
                sendAll(listMsg());
              }
            });
            c.on("error", function () {});
          });
        }
      });
    }
  };

  var room = null;
  var roomUnsub = [];
  var hostGoneTimer = 0;
  var hostPeerId = null;
  var roomRole = null;

  function peerSend(app, msg) {
    if (app.ports && app.ports.peerSub) app.ports.peerSub.send(msg);
  }

  function clearRoom() {
    roomUnsub.forEach(function (u) {
      try { u(); } catch (e) {}
    });
    roomUnsub = [];
    clearTimeout(hostGoneTimer);
    hostGoneTimer = 0;
    hostPeerId = null;
    roomRole = null;
    if (room) {
      var r = room;
      room = null;
      try { r.leave(); } catch (e) {}
    }
  }

  function wireRoom(app, r, code, isHost, name) {
    clearTimeout(hostGoneTimer);
    hostGoneTimer = 0;
    hostPeerId = null;
    roomRole = isHost ? "host" : "guest";
    room = r;
    roomUnsub.forEach(function (u) {
      try { u(); } catch (e) {}
    });
    roomUnsub = [];
    roomUnsub.push(
      r.onPeers(function (ch) {
        var peers = (ch.peers || []).map(function (p) {
          return {
            peer: p.peer,
            presence: p.presence || {},
            sameTab: !!p.sameTab
          };
        });
        peerSend(app, { t: "peers", peers: peers, joined: ch.joined || [], left: ch.left || [], updated: ch.updated || [] });
        if (!isHost) {
          var h = peers.find(function (p) {
            return p.presence && p.presence.role === "host" && !p.sameTab;
          });
          if (h) {
            hostPeerId = h.peer;
            clearTimeout(hostGoneTimer);
            hostGoneTimer = 0;
          } else if (hostPeerId && !hostGoneTimer) {
            var prev = hostPeerId;
            hostGoneTimer = setTimeout(function () {
              if (!room) return;
              var still = room.peers().some(function (p) { return p.peer === prev; });
              if (!still) peerSend(app, { t: "host-gone" });
            }, 5000);
          }
        }
      })
    );
    roomUnsub.push(
      r.on("st", function (m) {
        peerSend(app, { t: "st", peer: m.peer, data: m.data });
      })
    );
    roomUnsub.push(
      r.on("act", function (m) {
        peerSend(app, { t: "act", peer: m.peer, data: m.data });
      })
    );
    var mePeer = (r.peers().find(function (p) { return p.sameTab; }) || {}).peer || (isHost ? PREFIX + code : "");
    peerSend(app, { t: "joined", peer: mePeer, code: code, role: isHost ? "host" : "guest" });
    r.presence({ name: name, role: isHost ? "host" : "guest", t: Date.now() }).catch(function () {});
    if (!isHost) {
      r.emit("act", { k: "hi" }).catch(function () {});
    }
  }

  function attachPeerPorts(app) {
    if (!app.ports || !app.ports.peerCmd) return;
    app.ports.peerCmd.subscribe(function (cmd) {
      if (!cmd || typeof cmd !== "object") return;
      var op = cmd.op;
      if (op === "join") {
        var code = String(cmd.code || "").toLowerCase();
        var isHost = !!cmd.host;
        var name = String(cmd.name || "Giocatore").slice(0, 12);
        clearRoom();
        PeerRoom.join(code, isHost)
          .then(function (r) {
            wireRoom(app, r, code, isHost, name);
          })
          .catch(function (e) {
            peerSend(app, { t: "error", code: (e && e.code) || "network" });
          });
      } else if (op === "leave") {
        if (roomRole === "host" && room) {
          try { room.emit("st", { closed: 1 }); } catch (e) {}
        }
        clearRoom();
        peerSend(app, { t: "left" });
      } else if (op === "presence" && room) {
        room.presence(cmd.presence || {}).catch(function () {});
      } else if (op === "emit" && room) {
        room.emit(String(cmd.topic || ""), cmd.data).catch(function () {});
      }
    });
  }

  global.JuscPeerRoom = {
    PeerRoom: PeerRoom,
    attachPeerPorts: attachPeerPorts,
    clearRoom: clearRoom
  };
})(typeof window !== "undefined" ? window : globalThis);