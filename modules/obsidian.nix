{ config, ... }:
let
  inherit (config.flake.modules) homeManager;
in
{
  flake.modules.homeManager.obsidian =
    { config, pkgs, ... }:
    let
      obsidian = config.lib.nixGL.wrapLean pkgs.obsidian;
    in
    {
      imports = [ homeManager.nixgl ];

      home.packages = [ obsidian ];

      xdg.dataFile."applications/obsidian.desktop".text = ''
        [Desktop Entry]
        Version=1.5
        Type=Application
        Name=Obsidian
        Comment=Knowledge base
        Exec=obsidian --disable-font-subpixel-positioning %U
        Icon=obsidian
        Categories=Office;
        MimeType=x-scheme-handler/obsidian;
      '';
    };
}
