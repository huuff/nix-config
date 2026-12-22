# Home Manager module: OpenDesign daemon plus an optional caddy-served web frontend.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.open-design;

  daemonAddress = "127.0.0.1:${toString cfg.port}";

  # The SPA is built with OD_DAEMON_URL="", so it must be same-origin with the daemon.
  caddyfile = pkgs.writeText "open-design-web.Caddyfile" ''
    {
      auto_https off
      admin off
      persist_config off
    }

    http://${cfg.webFrontend.host}:${toString cfg.webFrontend.port} {
      # No `encode` here: gzip buffers the SSE stream.
      handle /api/* {
        reverse_proxy ${daemonAddress} {
          flush_interval -1
          transport http {
            read_timeout 86400s
            write_timeout 86400s
          }
        }
      }
      handle /artifacts/* {
        reverse_proxy ${daemonAddress}
      }
      handle /frames/* {
        reverse_proxy ${daemonAddress}
      }
      handle {
        root * ${cfg.webFrontend.package}
        try_files {path} {path}/ /index.html
        file_server
        encode gzip
      }
    }
  '';

  # The daemon finds agent CLIs on PATH, and systemd user units start with a minimal one.
  daemonPathEntries = [
    "${config.home.profileDirectory}/bin"
    "/run/wrappers/bin"
    "/etc/profiles/per-user/${config.home.username}/bin"
    "/run/current-system/sw/bin"
    "/nix/var/nix/profiles/default/bin"
    "/usr/local/bin"
    "/usr/bin"
    "/bin"
  ]
  ++ cfg.extraBinPaths;

  isLoopbackHost =
    host: host == "localhost" || host == "::1" || host == "[::1]" || lib.hasPrefix "127." host;

  daemonEnv = {
    OD_PORT = toString cfg.port;
    OD_DATA_DIR = toString cfg.dataDir;
    PATH = lib.concatStringsSep ":" daemonPathEntries;
  }
  // lib.optionalAttrs cfg.webFrontend.enable {
    # Otherwise the daemon rejects writes coming from the caddy port.
    OD_WEB_PORT = toString cfg.webFrontend.port;
  }
  // lib.optionalAttrs (cfg.webFrontend.allowedOrigins != [ ]) {
    OD_ALLOWED_ORIGINS = lib.concatStringsSep "," cfg.webFrontend.allowedOrigins;
  }
  // cfg.extraEnv;

  unit = description: {
    Description = description;
    After = [ "network-online.target" ];
    Wants = [ "network-online.target" ];
  };
in
{
  options.services.open-design = {
    enable = lib.mkEnableOption "OpenDesign, a local-first design daemon";

    package = lib.mkOption {
      type = lib.types.package;
      description = "Daemon package providing the `od` binary.";
    };

    port = lib.mkOption {
      type = lib.types.port;
      default = 7457;
      description = "Port the daemon API binds to.";
    };

    dataDir = lib.mkOption {
      type = lib.types.path;
      default = "${config.home.homeDirectory}/.od";
      defaultText = lib.literalExpression ''"''${config.home.homeDirectory}/.od"'';
      description = "Directory for the daemon's database, projects and artifacts.";
    };

    autoStart = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Whether to start the daemon as a systemd user service.";
    };

    environmentFile = lib.mkOption {
      type = lib.types.nullOr lib.types.path;
      default = null;
      example = "/run/secrets/open-design.env";
      description = "File of `KEY=VALUE` lines for the daemon; use it for secrets.";
    };

    extraEnv = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      default = { };
      description = "Extra non-secret environment variables for the daemon.";
    };

    extraBinPaths = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      example = [ "/opt/agents/bin" ];
      description = "Extra directories on the daemon's PATH, searched for agent CLIs.";
    };

    webFrontend = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = "Whether to serve the web frontend with caddy.";
      };

      package = lib.mkOption {
        type = lib.types.package;
        description = "Static export of the web frontend.";
      };

      port = lib.mkOption {
        type = lib.types.port;
        default = 5174;
        description = "Port the web frontend binds to.";
      };

      host = lib.mkOption {
        type = lib.types.str;
        default = "127.0.0.1";
        description = "Address the web frontend binds to.";
      };

      allowedOrigins = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [ ];
        example = [ "http://laptop.local:5174" ];
        description = "Non-loopback origins the daemon accepts API requests from.";
      };
    };
  };

  config = lib.mkIf cfg.enable (
    lib.mkMerge [
      {
        home.packages = [ cfg.package ];

        home.activation.openDesignDataDir = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
          run mkdir -p ${lib.escapeShellArg (toString cfg.dataDir)}
        '';

        assertions = [
          {
            assertion =
              !cfg.webFrontend.enable
              || isLoopbackHost cfg.webFrontend.host
              || cfg.webFrontend.allowedOrigins != [ ];
            message = ''
              services.open-design.webFrontend.host is not loopback, so the daemon rejects
              API writes unless services.open-design.webFrontend.allowedOrigins is set.
            '';
          }
        ];
      }

      (lib.mkIf cfg.autoStart {
        systemd.user.services.open-design = {
          Unit = unit "OpenDesign daemon";
          Install.WantedBy = [ "default.target" ];
          Service = {
            Type = "simple";
            ExecStart = "${lib.getExe cfg.package} --port ${toString cfg.port} --no-open";
            Environment = lib.mapAttrsToList (name: value: "${name}=${value}") daemonEnv;
            Restart = "on-failure";
            RestartSec = 3;
          }
          // lib.optionalAttrs (cfg.environmentFile != null) {
            EnvironmentFile = toString cfg.environmentFile;
          };
        };
      })

      (lib.mkIf cfg.webFrontend.enable {
        systemd.user.services.open-design-web = {
          Unit = unit "OpenDesign web frontend";
          Install.WantedBy = [ "default.target" ];
          Service = {
            Type = "simple";
            ExecStart = "${lib.getExe pkgs.caddy} run --config ${caddyfile} --adapter caddyfile";
            Restart = "on-failure";
            RestartSec = 3;
          };
        };
      })
    ]
  );
}
