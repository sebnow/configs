{ config, ... }:
let
  inherit (config.flake.modules) homeManager;
in
{
  # Qwen4-35B-A3B (35B MoE, 3B active) in Unsloth's dynamic 2-bit quantisation,
  # served by llama.cpp on the GPU through Vulkan, with an OpenAI-compatible
  # API on 127.0.0.1:8091.
  #
  # The `qwen4` socket listens on that port and starts the server on the first
  # connection, so clients such as pi boot it on demand. The server stops again
  # after it has been idle for a while, which hands the VRAM back.
  #
  # `qwen4-serve` runs the same server in the foreground. Its arguments are
  # passed to llama-server and override the defaults below; while the socket
  # holds 8091, set LLAMA_ARG_PORT to run it on another port.
  flake.modules.homeManager.qwen4 =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      # nixpkgs is built without Vulkan by default, hence the override. The
      # tag pin below predates the fact that nixpkgs now carries Qwen4 support
      # (ggml-org/llama.cpp#33626, in v1.1.1): it only keeps the Vulkan fixes
      # that landed after the tag (#33683, #33705). Drop the pin at the next
      # nixpkgs bump unless those fixes are still missing from the release.
      llama-cpp = config.lib.nixGL.wrapLean (
        (pkgs.llama-cpp.override { vulkanSupport = true; }).overrideAttrs {
          version = "0-b13019";
          src = pkgs.fetchFromGitHub {
            owner = "ggml-org";
            repo = "llama.cpp";
            tag = "b13019";
            hash = "sha256-JdkQ+KGzVid+gldAXCemJves/8/0GPdkGYZdXISKRR8=";
          };
          npmDepsHash = "sha256-ogXf1Ay3TnCLbkMcXVHdZhxL3PzJdlMT+RyXpcy/Qrw=";
        }
      );

      fetchModel =
        { filename, sha256 }:
        pkgs.fetchurl {
          url = "https://huggingface.co/unsloth/Qwen4-35B-A3B-GGUF/resolve/85a51187d937d87d799be9a10fa30732ee31432c/${filename}";
          inherit sha256;
        };

      # The transformer weights and the MTP draft head, all of which go on the
      # GPU.
      model = fetchModel {
        filename = "UD-IQ2_M/Qwen4-35B-A3B-UD-IQ2_M-00001-of-00002.gguf";
        sha256 = "01099c649b59bf60a5560403b198c0b95267fa631393d108e8ad2580b130be38";
      };

      # The 20B-parameter n-gram embedding table at IQ4_NL. Each token reads
      # only a few rows of it, so llama.cpp leaves it on disk and reads those
      # rows on demand instead of loading 11 GB.
      engram = fetchModel {
        filename = "UD-IQ2_M/Qwen4-35B-A3B-UD-IQ2_M-00002-of-00002.gguf";
        sha256 = "419b93856e79a6f2338160d98d3b6b75042c57786af92c3010405b7b808dc4b4";
      };

      # Images are rare in pi sessions, so the vision encoder runs on the CPU
      # and leaves its VRAM to the text model.
      visionProjector = fetchModel {
        filename = "mmproj-BF16.gguf";
        sha256 = "db3ccef727493272bd338ca87a3e186caaf5fe442118de1c561f7e07ac15a70e";
      };

      port = 8091;
      # llama-server can't take a socket from systemd, so the socket's proxy
      # forwards to it on this port.
      backendPort = 8092;
      alias = "qwen4-35b-a3b";
      # The model was trained on 1M tokens of context. Only its 10
      # sparse-attention layers of 40 keep a per-token KV cache, so at q8_0
      # each 128k of context costs about 1.7 GB. The MTP draft head is off:
      # it keeps a second copy of the KV cache and its speculative decode
      # crashes the Vulkan backend with a device lost error under load
      # (ggml-org/llama.cpp#27306), for a speedup that is not worth it.
      # Without the draft head, 256k of context takes about 17.5 GB of VRAM
      # including the weights and leaves room for the desktop on the 20 GB
      # card.
      contextWindow = 262144;
      serve = pkgs.writeShellApplication {
        name = "qwen4-serve";
        text = ''
          export LLAMA_ARG_PORT=''${LLAMA_ARG_PORT:-${toString port}}
          exec ${lib.getExe' llama-cpp "llama-server"} \
            --model ${model} \
            --ple ${engram} \
            --mmproj ${visionProjector} --no-mmproj-offload \
            --alias ${alias} \
            --host 127.0.0.1 \
            --n-gpu-layers 99 --flash-attn on \
            --ctx-size ${toString contextWindow} --parallel 1 \
            --cache-type-k q8_0 --cache-type-v q8_0 \
            --jinja \
            --temp 1.0 --top-p 0.95 --top-k 20 --min-p 0.0 \
            "$@"
        '';
      };
    in
    {
      imports = [ homeManager.nixgl ];

      config = lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
        home.packages = [ serve ];

        systemd.user.sockets.qwen4 = {
          Unit.Description = "Socket for the Qwen4-35B-A3B llama.cpp server";
          Socket.ListenStream = "127.0.0.1:${toString port}";
          Install.WantedBy = [ "sockets.target" ];
        };

        systemd.user.services.qwen4 = {
          Unit = {
            Description = "Proxy to the Qwen4-35B-A3B llama.cpp server";
            Requires = [ "qwen4-server.service" ];
            After = [ "qwen4-server.service" ];
          };
          Service.ExecStart = "${pkgs.systemd}/lib/systemd/systemd-socket-proxyd --exit-idle-time=30min 127.0.0.1:${toString backendPort}";
        };

        systemd.user.services.qwen4-server = {
          Unit = {
            Description = "llama.cpp server for Qwen4-35B-A3B (Unsloth UD-IQ2_M)";
            # Stops along with the proxy once the proxy has been idle.
            StopWhenUnneeded = true;
          };
          Service = {
            Environment = "LLAMA_ARG_PORT=${toString backendPort}";
            ExecStart = lib.getExe serve;
            # The proxy starts forwarding once this unit is up, so hold it in
            # starting until the model has loaded and /health answers.
            ExecStartPost = toString (
              pkgs.writeShellScript "qwen4-wait-healthy" ''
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
                name = "Qwen4 35B-A3B (Unsloth UD-IQ2_M, local llama.cpp)";
                reasoning = true;
                # The chat template takes off, low, high and xhigh.
                thinkingLevelMap = {
                  off = "off";
                  minimal = null;
                  low = "low";
                  medium = null;
                  high = "high";
                  xhigh = "xhigh";
                };
                # Qwen's recommended samplers: the server defaults suit
                # thinking, and non-thinking replies want these instead.
                samplingParamsByThinkingLevel.off = {
                  temperature = 0.7;
                  top_p = 0.8;
                  presence_penalty = 1.5;
                };
                input = [
                  "text"
                  "image"
                ];
                inherit contextWindow;
                maxTokens = 32768;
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
