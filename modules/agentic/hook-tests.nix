{ lib, ... }:
{
  perSystem =
    { pkgs, ... }:
    let
      tests = lib.filterAttrs (name: type: type == "regular" && lib.hasSuffix ".sh" name) (
        builtins.readDir ./hooks/tests
      );
    in
    {
      checks = lib.mapAttrs' (
        file: _:
        let
          name = lib.removeSuffix ".sh" file;
        in
        lib.nameValuePair "hook-${name}" (
          pkgs.runCommand "hook-test-${name}"
            {
              nativeBuildInputs = with pkgs; [
                gawk
                git
                gnugrep
                gnused
                jq
                jujutsu
                python3
              ];
            }
            ''
              export HOME=$TMPDIR
              # mdlint matches emoji, which grep rejects in the C locale.
              export LC_ALL=C.UTF-8
              cp -r ${./hooks} hooks
              chmod -R u+w hooks
              patchShebangs hooks
              # Tests write mock commands whose shebang is /bin/bash, which
              # the build sandbox lacks.
              sed -i 's|#!/bin/bash|#!${pkgs.runtimeShell}|' hooks/tests/*.sh
              bash hooks/tests/${file}
              touch $out
            ''
        )
      ) tests;
    };
}
