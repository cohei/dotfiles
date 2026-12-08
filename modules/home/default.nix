{
  config,
  pkgs,
  perSystem,
  ...
}:

{
  home.stateVersion = "26.11";

  home.homeDirectory =
    let
      username = config.home.username;
    in
    if username == "root" then "/root" else "/home/${username}";

  # Let Home Manager install and manage itself.
  programs.home-manager.enable = true;

  home.packages = with pkgs; [
    abduco
    perSystem.self.addtime
    bash-language-server
    bottom
    perSystem.self.cica
    circleci-cli
    coreutils-full
    difftastic
    perSystem.self.dotall
    duf
    dust
    dvtm
    elan
    fd
    ffmpeg
    fourmolu
    fswatch
    google-cloud-sdk
    hadolint
    hledger
    hwatch
    hyperfine
    jq
    kubo
    less
    perSystem.self.level-payment
    metals
    multitime
    ncdu
    nix-search-cli
    nixd
    parallel
    pijul
    procs
    pstree
    pwgen
    rust-analyzer
    sbt
    perSystem.self.shell-expansion
    rictydiminished-with-firacode
    shellcheck
    skktools
    tldr
    tokei
    typescript-language-server
    unused
    viu
    watch
    wget
    perSystem.self.xdg-files
    xdg-ninja
    xh
    yaml-language-server
    zstd
  ];

  home.language.base = "ja_JP.UTF-8";
  home.sessionVariables = {
    GHCUP_USE_XDG_DIRS = "yes";
    LESS = "--LONG-PROMPT --RAW-CONTROL-CHARS --quit-if-one-screen --no-init";
  };

  programs.alacritty = {
    enable = true;
    settings = {
      font = {
        normal.family = "Cica";
        size = 14.5;
      };
      window = {
        padding = {
          x = 5;
          y = 5;
        };
        dimensions = {
          columns = 150;
          lines = 50;
        };
        option_as_alt = "Both";
      };
      bell.duration = 500;
      selection.save_to_clipboard = true;
      cursor = {
        style.blinking = "On";
        blink_timeout = 0;
      };
      keyboard.bindings = [
        # for Claude Code
        {
          key = "Enter";
          mods = "Shift";
          chars = "\r";
        }
      ];
    };
  };

  programs.bat = {
    enable = true;
    config = {
      theme = "base16-256";
    };
  };

  programs.direnv = {
    enable = true;
    nix-direnv.enable = true;
  };

  programs.eza = {
    enable = true;
    extraOptions = [
      "--classify"
      "--time-style=long-iso"
    ];
  };

  programs.fish = {
    enable = true;
    functions.tapp = "tee (tty)";
    functions.tmpdir = "cd (mktemp --directory)";
    shellAbbrs.aa = "arch -arm64";
    shellAliases.bathelp = "bat --language help --style plain";
    shellInit = ''
      set fish_greeting
    '';
  };

  programs.mergiraf.enable = true;

  programs.nushell.enable = true;

  programs.skim = {
    enable = true;
    defaultOptions = [
      # The 16 theme paints border and scrollbar in ANSI black, invisible on a dark background,
      # so override them with bright black (8), which stays gray on both light and dark backgrounds
      "--color 16,border:8,scrollbar:8"
    ];
    historyWidgetOptions = [ "--no-sort" ];
  };

  programs.zoxide.enable = true;

  xdg = {
    enable = true;
    localBinInPath = true;
  };
}
