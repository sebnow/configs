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
