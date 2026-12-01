{ config, ... }:
let
  inherit (config.flake.modules) homeManager;
in
{
  flake.modules.homeManager.hex =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      # Hex transcribes on the GPU through Vulkan and draws its window with
      # GL, so on a foreign distro it needs nixGL to find the host drivers.
      hex = config.lib.nixGL.wrapLean pkgs.anomaly-hex;
    in
    {
      imports = [ homeManager.nixgl ];

      home.packages = [ hex ];

      # Hex pastes by sending Ctrl+V, which terminals such as Ghostty don't
      # bind; Ctrl+Shift+V pastes in terminals and in most other apps.
      # `settings apply` keeps settings not named here.
      home.activation.hexSettings = lib.mkIf pkgs.stdenv.hostPlatform.isLinux (
        lib.hm.dag.entryAfter [ "reloadSystemd" ] ''
          if ! run ${lib.getExe hex} settings apply ${
            (pkgs.formats.json { }).generate "hex-settings.json" { paste_with_shift = true; }
          }; then
            warnEcho "Hex didn't apply its settings; see the message above."
          fi
        ''
      );

      # Mirrors the unit Hex's own Linux packages ship.
      systemd.user.services.hex = lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
        Unit = {
          Description = "Hex background dictation";
          PartOf = [ "graphical-session.target" ];
          After = [ "graphical-session.target" ];
          StartLimitIntervalSec = 60;
          StartLimitBurst = 5;
        };
        Service = {
          Type = "notify";
          NotifyAccess = "main";
          ExecStart = "${lib.getExe hex} service";
          EnvironmentFile = "-%h/.local/share/hex/session.env";
          Restart = "on-failure";
          RestartSec = 3;
          TimeoutStopSec = 30;
          UMask = "0077";
        };
        Install.WantedBy = [ "graphical-session.target" ];
      };
    };
}
