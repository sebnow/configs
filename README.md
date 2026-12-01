# configs

Personal Home Manager configuration and NixOS virtual machines,
structured as a Nix flake using [flake-parts][] and [import-tree][].

## Prerequisites

- [Nix][] with flakes enabled

## Usage

Apply the configuration:

```sh
nix run home-manager/master -- switch --flake .
```

### niri session setup

Install the system-level packages from Arch's `extra` repository:

```sh
sudo pacman -S niri xwayland-satellite
```

`niri` ships the compositor binary, `niri-session`, the GDM session entry,
the systemd user units, and the xdg-desktop-portal config.
`xwayland-satellite` provides XWayland support for X11 apps running under niri.
Both packages come from pacman rather than home-manager:
GDM and other multi-user services discover their artifacts via `/usr/share/`,
which is outside the user scope home-manager manages.

The runtime config lives in `modules/niri/config.kdl`.
Edit that file in the repo, then run `home-manager switch` to deploy the change.

### Virtual machines

Build and run a NixOS VM:

```sh
nix run .#nixosConfigurations.devvm.config.system.build.vm
```

`devvm` is a niri desktop with the same home-manager modules as the main configuration.
`agentvm` is a headless VM that runs the orchestrator daemon;
see [its README](modules/vms/agentvm/README.md) for setup.

### Checks

```sh
nix flake check
```

runs the Claude Code hook test suites and validates the niri config.

## Structure

The flake uses the [Dendritic Pattern][]:
every file under `modules/` is a flake-parts module,
automatically imported via import-tree.

### Modules

| Module             | Purpose                                                                                   |
| ------------------ | ----------------------------------------------------------------------------------------- |
| `agentic`          | Claude Code and Pi coding agent setup with skills, agents, hooks, permissions, and tools  |
| `catppuccin`       | Catppuccin theming across programs                                                        |
| `flake-parts`      | Flake-parts module system plumbing                                                        |
| `fonts`            | Iosevka, Lato, and Literata fonts and fontconfig                                          |
| `gnome`            | GNOME Terminal settings                                                                   |
| `go`               | Go environment variables (GOBIN, GOPATH, GOMODCACHE)                                      |
| `hex`              | Hex dictation with a pinned transcription model, as a systemd user service                |
| `home-manager`     | Builds the `configurations.homeManager` entries into Home Manager configurations          |
| `ipfs`             | Kubo IPFS daemon as a systemd user service                                                |
| `mdbase-tasknotes` | mdbase-tasknotes CLI for markdown tasks                                                   |
| `neovim`           | Neovim with plugins and Tree-sitter grammars                                              |
| `niri`             | niri Wayland compositor config and noctalia-shell integration                             |
| `nixgl`            | `config.lib.nixGL.wrapLean`, a nixGL wrapper that leaves out the wrapped package's inputs |
| `nixos`            | Builds the `configurations.nixos` entries into NixOS configurations                       |
| `obsidian`         | Obsidian with nixGL wrapping                                                              |
| `overlays`         | nixGL overlay                                                                             |
| `shell`            | Bash, Zsh, bat, eza, fzf, starship                                                        |
| `source-control`   | Jujutsu (primary) and Git with delta                                                      |
| `terminals`        | Ghostty                                                                                   |
| `users`            | The `sebnow@stribog` Home Manager configuration                                           |
| `vms`              | The `devvm` and `agentvm` NixOS configurations                                            |

### Packages

| Package            | Description                                                 |
| ------------------ | ----------------------------------------------------------- |
| `mdbase-tasknotes` | Standalone CLI for managing markdown tasks via mdbase       |
| `zigdoc`           | Terminal documentation viewer for the Zig standard library  |

[Nix]: https://nixos.org
[flake-parts]: https://github.com/hercules-ci/flake-parts
[import-tree]: https://github.com/vic/import-tree
[Dendritic Pattern]: https://github.com/mightyiam/dendritic
