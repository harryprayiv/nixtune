# The page: static files from packages/nixtune-web, one websocket to MPD
# through websocat, and a capabilities file written at build time so the
# page knows which modules exist without asking anything.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.nixtune;

  # HTTPS as well as HTTP, when both halves of a certificate are named.
  tlsOn = cfg.ui.tls.certificateFile != null && cfg.ui.tls.keyFile != null;

  modules = [
    {
      kind = "mpd";
      enabled = true;
    }
    {
      kind = "airplay";
      enabled = cfg.renderers.airplay.enable;
    }
    {
      kind = "upnp_renderer";
      enabled = cfg.renderers.upnp.enable;
    }
  ];

  capabilities = pkgs.writeTextDir "capabilities.json" (
    builtins.toJSON {
      hostname = config.networking.hostName;
      hardware = {
        # The board and the output, as one string: "pi5-dac2hd",
        # "pi4-headphones", "other-usb". The page decodes it and does not
        # use it.
        profile = "${cfg.hardware.board}-${cfg.hardware.audio}";
        output = cfg.output.kind;
        card = cfg.output.card;
        mixer = cfg.output.mixer;
      };
      modules = map (m: m.kind) (lib.filter (m: m.enabled) modules);
      library = cfg.library.export != null;
      stations = cfg.radio.stations;
      websocketPath = "/ws";
      # Where volume changes go. Null means MPD's own mixer takes them
      # (setvol); a path means the helper in volume.nix does, because MPD
      # cannot write this card's mixer. The page reads the level from MPD
      # either way.
      volumePath = cfg.volume.path;
      # Where cover images are served from, or null when there is no
      # library or album art is off. art.nix fills that cache and owns the
      # nginx location that serves it.
      artPath = cfg.art.path;
      # Where YouTube links go, or null when youtube.nix is off. Like the
      # volume helper, a socket nginx serves beside the page.
      youtubePath = cfg.youtube.path;
      # The album artist youtube.nix tags downloads with, which the page
      # pins to the top of the artist column; null when it is off.
      youtubeArtist = cfg.youtube.pinnedArtist;
      # The folder those downloads land in, relative to the library, or
      # null. In that one folder the art cache holds a picture per file
      # (art.nix), and the page has to know which folder that is.
      youtubeDirectory = if cfg.youtube.path != null then cfg.youtube.directory else null;
      # Where the page asks the catalog, or null when no machine keeps
      # one for this library (services.nixtune.catalog.url). A path on
      # this host, which nginx proxies below.
      catalogPath = if cfg.catalog.url != null then "/catalog" else null;
      # Where the page reads the lyrics the player keeps, or null when it
      # keeps none (lyrics.nix).
      lyricsPath = cfg.lyrics.path;
      # This room and every declared room, for the page's Rooms view, or
      # null without multiroom. Each room's coordinator answers on a
      # websocket at /room on the port its page is served on
      # (multiroom.nix), and the page opens one to each. Only names and
      # addresses: the keys stay in the room's own configuration.
      multiroom =
        if cfg.multiroom.enable then
          {
            room = cfg.multiroom.room;
            peers = lib.mapAttrsToList (name: p: {
              inherit name;
              inherit (p) host port;
            }) cfg.multiroom.peers;
            # The mixes the Rooms view offers by name
            # (multiroom.presets), as lists, which is how the page
            # reads them.
            presets = lib.mapAttrsToList (name: p: {
              inherit name;
              levels = lib.mapAttrsToList (room: level: { inherit room level; }) p.levels;
              travel = lib.concatLists (
                lib.mapAttrsToList (
                  focus: rooms: lib.mapAttrsToList (room: ms: { inherit focus room ms; }) rooms
                ) p.acoustics
              );
            }) cfg.multiroom.presets;
            # The zones (multiroom.zones), which the Rooms view draws as
            # one listing each. airplay is the name of the zone's own
            # AirPlay receiver, or null for a zone declared without one.
            zones = lib.mapAttrsToList (name: z: {
              inherit name;
              inherit (z) title leader rooms;
              airplay = if z.airplay.enable then z.airplay.name else null;
            }) cfg.multiroom.zones;
          }
        else
          null;
      maxVolume = cfg.mpd.maxVolume;
      # Party mode and how many votes it takes to drop a track. Both are
      # build-time facts, like everything else here.
      party = cfg.party.enable;
      requestsNext = cfg.party.requestsNext;
      requestLimit = cfg.party.requests.limit;
      requestRefill = cfg.party.requests.refillMinutes;
      boostLimit = cfg.party.boosts.limit;
      boostRefill = cfg.party.boosts.refillMinutes;
      vetoes = cfg.party.vetoes;
      publicUrl = cfg.ui.publicUrl;
      hostPath = cfg.ui.hostPath;
    }
  );

  # The QR code the host page shows, rendered once at build time. Nothing
  # in the bundle knows how to draw one, and the address it encodes is a
  # build-time fact.
  qr =
    pkgs.runCommand "nixtune-qr"
      {
        nativeBuildInputs = [ pkgs.qrencode ];
      }
      ''
        mkdir -p $out
        qrencode -t SVG -m 2 -o $out/qr.svg ${lib.escapeShellArg cfg.ui.publicUrl}
      '';

  root = pkgs.symlinkJoin {
    name = "nixtune-ui-root";
    paths = [
      cfg.ui.package
      capabilities
      qr
    ];
  };

  websocketPort = 8600;
in
{
  config = lib.mkIf (cfg.enable && cfg.ui.enable) {
    # websocat turns one browser websocket into one MPD connection. Text
    # mode: the MPD protocol is UTF-8 lines, and the browser gets one message
    # per line.
    systemd.services.nixtune-websocket = {
      description = "nixtune: websocket to MPD";
      wantedBy = [ "multi-user.target" ];
      after = [ "mpd.service" ];
      requires = [ "mpd.service" ];
      serviceConfig = {
        ExecStart = "${lib.getExe pkgs.websocat} -t -E ws-l:127.0.0.1:${toString websocketPort} tcp:127.0.0.1:${toString cfg.mpd.port}";
        Restart = "always";
        RestartSec = 2;
        DynamicUser = true;
        NoNewPrivileges = true;
        ProtectSystem = "strict";
        ProtectHome = true;
        PrivateTmp = true;
      };
    };

    services.nginx = {
      enable = true;
      recommendedProxySettings = true;
      virtualHosts.nixtune = {
        default = true;
        # Both families, as nginx's own default: a peer room or a phone
        # that resolves this host to its IPv6 address first is answered
        # there rather than refused.
        listen = [
          {
            addr = "0.0.0.0";
            port = cfg.ui.port;
          }
        ]
        ++ lib.optional config.networking.enableIPv6 {
          addr = "[::]";
          port = cfg.ui.port;
        }
        # The same page over HTTPS as well, when a certificate is named
        # (ui.tls). HTTP stays: the rooms reach each other on it.
        ++ lib.optional tlsOn {
          addr = "0.0.0.0";
          port = cfg.ui.tls.port;
          ssl = true;
        }
        ++ lib.optional (tlsOn && config.networking.enableIPv6) {
          addr = "[::]";
          port = cfg.ui.tls.port;
          ssl = true;
        };
        addSSL = tlsOn;
        sslCertificate = lib.mkIf tlsOn cfg.ui.tls.certificateFile;
        sslCertificateKey = lib.mkIf tlsOn cfg.ui.tls.keyFile;
        inherit root;
        locations = {
          # Every path that is not a file is the page; the page reads the
          # path to choose its role (ui.hostPath).
          #
          # NO BROWSER CACHING, AND WHY. Every file here is in the Nix
          # store, where every mtime is 1970-01-01. nginx would send that
          # as Last-Modified with no lifetime, and a browser then applies
          # heuristic freshness, ten percent of the file's age: about five
          # years. A phone that loaded index.js once would not ask for it
          # again after a deploy. So the page is served no-store, and the
          # mtime-based validators are off because from the store they say
          # nothing. The bundle is kilobytes on a LAN.
          "/" = {
            tryFiles = "$uri $uri/ /index.html";
            extraConfig = ''
              add_header Cache-Control "no-store";
              etag off;
              if_modified_since off;
            '';
          };

          "/ws" = {
            proxyPass = "http://127.0.0.1:${toString websocketPort}";
            proxyWebsockets = true;
            extraConfig = ''
              proxy_read_timeout 1h;
            '';
          };
        }
        // lib.optionalAttrs (cfg.catalog.url != null) {
          # The catalog's api on whichever machine keeps it. Proxied so
          # the page asks its own origin. Short timeouts on purpose: the
          # page waits for this before it queues an album, and a catalog
          # that is down must cost a couple of seconds and no more. The
          # page then orders the album from MPD's tags alone.
          "/catalog/" = {
            proxyPass = "${cfg.catalog.url}/";
            extraConfig = ''
              proxy_connect_timeout 2s;
              proxy_read_timeout 8s;
              proxy_send_timeout 4s;
              client_max_body_size 2m;
              add_header Cache-Control "no-store";
            '';
          };
        };
      };
    };

    assertions = [
      {
        assertion = (cfg.ui.tls.certificateFile == null) == (cfg.ui.tls.keyFile == null);
        message = "services.nixtune.ui.tls.certificateFile and services.nixtune.ui.tls.keyFile are set together or not at all.";
      }
    ];

    networking.firewall.allowedTCPPorts = [ cfg.ui.port ] ++ lib.optional tlsOn cfg.ui.tls.port;
  };
}