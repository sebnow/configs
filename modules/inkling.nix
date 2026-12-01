{ config, ... }:
let
  inherit (config.flake.modules) homeManager;
in
{
  # Ora Computing's 2.6 bpw quantisation of Thinking Machines' Inkling-2-Mini
  # (26B MoE), served by llama.cpp on the GPU through Vulkan, with an
  # OpenAI-compatible API on 127.0.0.1:8091.
  #
  # The `inkling` socket listens on that port and starts the server on the
  # first connection, so clients such as pi boot it on demand. The server
  # stops again after it has been idle for a while, which hands the VRAM back.
  #
  # `inkling-serve` runs the same server in the foreground. Its arguments are
  # passed to llama-server and override the defaults below; while the socket
  # holds 8091, set LLAMA_ARG_PORT to run it on another port.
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

      port = 8091;
      # llama-server can't take a socket from systemd, so the socket's proxy
      # forwards to it on this port.
      backendPort = 8092;
      alias = "inkling-2-mini-ora";

      # The model was trained on 1M tokens of context. With a q8_0 KV cache
      # 256k takes about 13 GB of VRAM including the weights, which leaves
      # room for the desktop on a 20 GB card; each doubling adds roughly 2.7 GB.
      serve = pkgs.writeShellApplication {
        name = "inkling-serve";
        text = ''
          export LLAMA_ARG_PORT=''${LLAMA_ARG_PORT:-${toString port}}
          exec ${lib.getExe' llama-cpp "llama-server"} \
            --model ${model} \
            --mmproj ${visionProjector} \
            --alias ${alias} \
            --host 127.0.0.1 \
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

        systemd.user.sockets.inkling = {
          Unit.Description = "Socket for the Inkling-2-Mini llama.cpp server";
          Socket.ListenStream = "127.0.0.1:${toString port}";
          Install.WantedBy = [ "sockets.target" ];
        };

        systemd.user.services.inkling = {
          Unit = {
            Description = "Proxy to the Inkling-2-Mini llama.cpp server";
            Requires = [ "inkling-server.service" ];
            After = [ "inkling-server.service" ];
          };
          Service.ExecStart = "${pkgs.systemd}/lib/systemd/systemd-socket-proxyd --exit-idle-time=30min 127.0.0.1:${toString backendPort}";
        };

        systemd.user.services.inkling-server = {
          Unit = {
            Description = "llama.cpp server for Inkling-2-Mini (Ora 2.6 bpw)";
            # Stops along with the proxy once the proxy has been idle.
            StopWhenUnneeded = true;
          };
          Service = {
            Environment = "LLAMA_ARG_PORT=${toString backendPort}";
            ExecStart = lib.getExe serve;
            # The proxy starts forwarding once this unit is up, so hold it in
            # starting until the model has loaded and /health answers.
            ExecStartPost = toString (
              pkgs.writeShellScript "inkling-wait-healthy" ''
                until ${lib.getExe pkgs.curl} -sf http://127.0.0.1:${toString backendPort}/health >/dev/null; do
                  sleep 1
                done
              ''
            );
            TimeoutStartSec = 300;
            Restart = "on-failure";
          };
        };

        # pi reaches the server through the socket, and starts on it.
        pi.initialSettings = {
          defaultProvider = "llama-local";
          defaultModel = alias;
          enabledModels = [ "llama-local/${alias}" ];
        };

        pi.models = {
          providers.llama-local = {
            baseUrl = "http://127.0.0.1:${toString port}/v1";
            api = "openai-completions";
            apiKey = "none";
            models = [
              {
                id = alias;
                name = "Inkling 2 Mini (Ora 2.6 bpw, local llama.cpp)";
                reasoning = true;
                thinkingLevelMap = {
                  off = "none";
                  xhigh = "xhigh";
                };
                input = [
                  "text"
                  "image"
                ];
                contextWindow = 262144;
                maxTokens = 16384;
                cost = {
                  input = 0;
                  output = 0;
                  cacheRead = 0;
                  cacheWrite = 0;
                };
              }
            ];
          };
        };
      };
    };
}
