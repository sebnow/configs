{ ... }:
{
  # A replacement for home-manager's `config.lib.nixGL.wrap`. That one builds
  # the wrapper with `pkg.overrideAttrs`, so the wrapper keeps every build
  # input of the package it wraps: wrapping ghostty downloads zig and
  # ghostty's zig package cache even though ghostty itself is substituted.
  # This builds a fresh derivation that depends only on the package's outputs.
  #
  # `config.lib.nixGL.wrapLean pkg` returns `pkg` unchanged unless nixGL is
  # configured through `targets.genericLinux.nixGL` on Linux, so it is safe to
  # call on macOS and NixOS.
  flake.modules.homeManager.nixgl =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    {
      key = "configs#homeManager.nixgl";

      lib.nixGL.wrapLean =
        let
          cfg = config.targets.genericLinux.nixGL;

          vendor =
            {
              mesa = "Intel";
              nvidia = "Nvidia";
            }
            .${cfg.defaultWrapper}
              or (throw "nixgl: wrapLean does not support defaultWrapper = \"${cfg.defaultWrapper}\"");

          system = pkgs.stdenv.hostPlatform.system;
          glExe = lib.getExe cfg.packages.${system}."nixGL${vendor}";
          vulkanExe = lib.optionalString cfg.vulkan.enable (
            lib.getExe cfg.packages.${system}."nixVulkan${vendor}"
          );

          launcher = pkgs.writeShellScript "nixgl-launcher" ''
            exec ${glExe} ${vulkanExe} "$@"
          '';

          wrap =
            pkg:
            let
              outputs = pkg.outputs or [ "out" ];
            in
            (pkgs.runCommandLocal pkg.name
              {
                inherit outputs;
                nativeBuildInputs = [ pkgs.makeWrapper ];
                passthru = pkg.passthru or { };
                meta = pkg.meta or { };
              }
              ''
                ${lib.concatMapStrings (o: ''
                  cp -rs --no-preserve=mode ${pkg.${o}} ''$${o}
                '') outputs}

                rm -rf $out/bin
                mkdir -p $out/bin
                shopt -s nullglob
                for file in ${pkg.out}/bin/*; do
                  prog="$(basename "$file")"
                  makeWrapper ${launcher} "$out/bin/$prog" \
                    --argv0 "$prog" \
                    --add-flags "$file"
                done

                # Point launchers at the wrapped binaries.
                for f in $out/share/applications/*.desktop \
                         $out/share/systemd/user/*.service \
                         $out/share/dbus-1/services/*.service; do
                  if grep -q ${pkg.out} "$f"; then
                    src="$(readlink "$f")"
                    rm "$f"
                    sed "s|${pkg.out}|$out|g" "$src" > "$f"
                  fi
                done
              ''
            )
            // {
              # Home-manager modules may call `package.override`; forward it to
              # the wrapped package and wrap the result.
              override = lib.setFunctionArgs (args: wrap (pkg.override args)) (
                lib.functionArgs (pkg.override or (_: { }))
              );
            };
        in
        pkg:
        if
          pkgs.stdenv.hostPlatform.isLinux && config.targets.genericLinux.enable && cfg.packages != null
        then
          wrap pkg
        else
          pkg;
    };
}
