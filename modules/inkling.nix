{ config, ... }:
let
  inherit (config.flake.modules) homeManager;
in
{
  # Ora Computing's 2.6 bpw quantisation of Thinking Machines' Inkling-2-Mini
  # (26B MoE), served by llama.cpp on the GPU through Vulkan.
  #
  # `inkling-serve` runs the server in the foreground; the `inkling` user unit
  # runs the same command but is not enabled, so start it by hand with
  # `systemctl --user start inkling`. Either one listens on 127.0.0.1:8091 with
  # an OpenAI-compatible API. Extra arguments to `inkling-serve` are passed to
  # llama-server and override the defaults below.
  flake.modules.homeManager.inkling =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      # The model card names llama.cpp b12858 as the tested release; nixpkgs
      # ships an older one (v1.1.0, build b12774) without Vulkan.
      llama-cpp = config.lib.nixGL.wrapLean (
        (pkgs.llama-cpp.override { vulkanSupport = true; }).overrideAttrs {
          version = "0-b12858";
          src = pkgs.fetchFromGitHub {
            owner = "ggml-org";
            repo = "llama.cpp";
            tag = "b12858";
            hash = "sha256-mT5JF/xloiwuNtMyfS3CNaD+V/ZSWn1ZTBa8cxDDSEI=";
          };
          npmDepsHash = "sha256-ogXf1Ay3TnCLbkMcXVHdZhxL3PzJdlMT+RyXpcy/Qrw=";
        }
      );

      fetchModel =
        { filename, sha256 }:
        pkgs.fetchurl {
          url = "https://huggingface.co/oracomputing/Inkling-2-Mini-Ora-GGUF/resolve/bb3f8842fbaa865e000796de404d737b604b2728/${filename}";
          inherit sha256;
        };

      model = fetchModel {
        filename = "Inkling-2-Mini-Ora-2.6bpw.gguf";
        sha256 = "c301933ae1023faae1831c0fac38b0605a442d23cf98435de5505ab1b1e8bd3b";
      };

      visionProjector = fetchModel {
        filename = "mmproj-Inkling-2-Mini-BF16.gguf";
        sha256 = "e86937671dcf6bd6bb512ed6c1cc0586fad5cdc0672786e2dd8b7dba619b06da";
      };

      # The model was trained on 1M tokens of context. With a q8_0 KV cache
      # 256k takes about 13 GB of VRAM including the weights, which leaves
      # room for the desktop on a 20 GB card; each doubling adds roughly 2.7 GB.
      serve = pkgs.writeShellApplication {
        name = "inkling-serve";
        text = ''
          exec ${lib.getExe' llama-cpp "llama-server"} \
            --model ${model} \
            --mmproj ${visionProjector} \
            --alias inkling-2-mini-ora \
            --host 127.0.0.1 --port 8091 \
            --n-gpu-layers 99 --flash-attn on \
            --ctx-size 262144 --parallel 1 \
            --cache-type-k q8_0 --cache-type-v q8_0 \
            --jinja --temp 1.0 \
            --chat-template-kwargs '{"reasoning_effort": "none"}' \
            "$@"
        '';
      };
    in
    {
      imports = [ homeManager.nixgl ];

      config = lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
        home.packages = [ serve ];

        # No Install section: the unit stays disabled and starts only on demand.
        systemd.user.services.inkling = {
          Unit.Description = "llama.cpp server for Inkling-2-Mini (Ora 2.6 bpw)";
          Service = {
            ExecStart = lib.getExe serve;
            Restart = "on-failure";
          };
        };
      };
    };
}
