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

      # Hex's catalog pins each model to a Hugging Face revision and SHA-256
      # (src/transcription/artifacts.rs and models.rs upstream). Fetching them
      # here keeps one copy in the Nix store for every account on the machine;
      # Hex reads them through symlinks in its models folder.
      fetchModel =
        {
          repository,
          revision,
          filename,
          sha256,
        }:
        pkgs.fetchurl {
          url = "https://huggingface.co/${repository}/resolve/${revision}/${filename}";
          inherit sha256;
        };

      # Parakeet v3 covers 25 languages, so other tools can transcribe with
      # this file instead of keeping a second speech model.
      model = {
        id = "parakeet_v3";
        artifact = {
          repository = "handy-computer/parakeet-tdt-0.6b-v3-gguf";
          revision = "85ac09ea12fc4b1112fa76810059364bc6adc9de";
          filename = "parakeet-tdt-0.6b-v3-Q8_0.gguf";
          sha256 = "5859f77944efcd8eafa23a6350731960b2b55b2203df51f319665c807d802cc7";
        };
      };

      # Silero VAD; Hex downloads it with every transcription model and skips
      # audio it finds no speech in.
      speechDetector = {
        repository = "handy-computer/silero-vad-v6.2-gguf";
        revision = "a9b2d61c20ae4ddf3644edb34969e8185a485448";
        filename = "silero-vad-v6.2-F32.gguf";
        sha256 = "0d871a800c420fdd5d1b17a3aea4296d1c39608f0ff4a9295eb76457eb1c88e6";
      };
    in
    {
      imports = [ homeManager.nixgl ];

      home.packages = [ hex ];

      # The models folder is owned by this config, so replace any copy Hex
      # downloaded itself.
      home.file = lib.mkIf pkgs.stdenv.hostPlatform.isLinux (
        lib.listToAttrs (
          map
            (artifact: {
              name = ".local/share/hex/models/${artifact.filename}";
              value = {
                source = fetchModel artifact;
                force = true;
              };
            })
            [
              model.artifact
              speechDetector
            ]
        )
      );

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
          if ! run ${lib.getExe hex} model use ${model.id}; then
            warnEcho "Hex didn't switch to ${model.id}; see the message above."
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
