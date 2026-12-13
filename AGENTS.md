# AGENTS.md

A Nix dotfiles repository whose flake outputs follow the directory conventions of numtide/blueprint. Home Manager configures the user environment on Linux and macOS, and nix-darwin configures macOS system settings.

## Hosts

`sandbox-mac` and `sandbox-container` exist so CI exercises the same configuration as the real machine, so divergence between hosts is kept minimal. A shared module that needs a host-specific value stays imported everywhere, with the value set in each `hosts/<host>/darwin-configuration.nix`; the import is not moved down to a single host.

## Module vs Package

- `modules/home/<name>` configures or installs something for the user (`home.packages`, `programs.*`, `xdg.configFile`, fish abbreviations).
- `packages/<name>` builds an artifact (`writeShellApplication`, `mkDerivation`, a Haskell `Main.hs` with `default.nix`), which modules consume via `perSystem.self.<name>`.

Platform-specific settings are guarded with `lib.mkIf pkgs.stdenv.hostPlatform.isDarwin`.

## Claude user memory

Claude Code's global user memory (`~/.claude/CLAUDE.md`) is generated from `modules/home/claude-code/context.md` via `programs.claude-code.context`.

## Commands

- `nix run` (this checkout) or `nix run github:cohei/dotfiles` applies the configuration through `packages/activate.nix`, which runs `darwin-rebuild switch` on macOS and `home-manager switch` on Linux.
- Activating affects the whole machine: ask the user before running it, then run it yourself once confirmed. `build` in place of `switch` needs no confirmation.
- Isolated testing runs in a Docker container: see [README.md](README.md).

## Change conventions

- Commit subjects carry a `Component:` prefix, the component's own name (`Emacs: cabal-mode`, `Claude Code: run docker outside the sandbox`).
- When editing this file, write facts and conventions, not procedural how-to; omit standard tool behavior and directory listings (they go stale; state the pattern instead).
- Match each heading and subject to its scope: generic guidance as "AI agent", agent-specific facts (e.g. Claude's user memory) under that agent's name.
