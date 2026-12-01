{ inputs, ... }:
{
  flake.modules.homeManager.agentic =
    {
      pkgs,
      config,
      lib,
      ...
    }:
    let
      piThemes = inputs.pi-coding-agent-catppuccin.packages.${pkgs.stdenv.hostPlatform.system}.default;
      json = pkgs.formats.json { };
      cfg = config.pi;

      # pi writes settings.json and models.json itself, when a model or
      # setting is changed from inside it, so they can't be read-only links
      # into the store. Each switch merges this config into the files pi
      # owns instead: `under` fills keys the file doesn't have, `over`
      # replaces the keys it names, and everything else is left to pi.
      mergeIntoFile =
        {
          file,
          under ? { },
          over ? { },
        }:
        ''
          f="$HOME/.pi/agent/${file}"
          run mkdir -p "$(dirname "$f")"
          current=$(mktemp)
          if [ -s "$f" ]; then cat "$f" > "$current"; else echo '{}' > "$current"; fi
          merged=$(mktemp)
          ${lib.getExe pkgs.jq} --slurpfile under ${json.generate "pi-${file}-under" under} \
            --slurpfile over ${json.generate "pi-${file}-over" over} \
            '$under[0] * . * $over[0]' "$current" > "$merged"
          rm "$current"
          if cmp -s "$merged" "$f"; then rm "$merged"; else run mv "$merged" "$f"; fi
        '';
    in
    {
      options.pi = {
        settings = lib.mkOption {
          type = json.type;
          default = { };
          description = "Settings written into pi's settings.json on every switch.";
        };
        initialSettings = lib.mkOption {
          type = json.type;
          default = { };
          description = "Settings written into pi's settings.json only where it doesn't set them, so pi can change them.";
        };
        models = lib.mkOption {
          type = json.type;
          default = { };
          description = "Entries written into pi's models.json on every switch.";
        };
      };

      config = {
        home.packages = [ pkgs.pi-coding-agent ];

        home.file.".pi/agent/themes/catppuccin-${config.catppuccin.flavor}.json".source =
          "${piThemes}/share/pi/themes/catppuccin-${config.catppuccin.flavor}.json";

        pi.settings = {
          quietStartup = true;
          editorPaddingX = 1;
          theme = "catppuccin-${config.catppuccin.flavor}";
        };

        # The model choices are pi's to change, from /model and /scoped-models.
        pi.initialSettings = {
          defaultProvider = lib.mkDefault "github-copilot";
          defaultModel = lib.mkDefault "claude-sonnet-4.6";
          enabledModels = [
            "github-copilot/claude-sonnet-4.6"
            "github-copilot/claude-opus-4.8"
            "github-copilot/gpt-5.5"
          ];
        };

        pi.models."$schema" = "https://pi.dev/schemas/models.schema.json";

        # After linkGeneration, so a settings.json left as a link by an older
        # generation has been removed and is seeded afresh.
        home.activation.piConfig = lib.hm.dag.entryAfter [ "linkGeneration" ] ''
          ${mergeIntoFile {
            file = "settings.json";
            under = cfg.initialSettings;
            over = cfg.settings;
          }}
          ${mergeIntoFile {
            file = "models.json";
            over = cfg.models;
          }}
        '';

        home.file.".pi/agent/AGENTS.md".source = ./agents.md;

        home.file.".pi/agent/skills" = {
          source = ./skills;
          recursive = true;
        };
      };
    };
}
