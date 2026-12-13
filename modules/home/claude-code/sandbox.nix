{ config, ... }:

{
  programs.claude-code.settings = {
    permissions.ask = [
      "Bash(dangerouslyDisableSandbox:true)"
    ];
    sandbox = {
      enabled = true;
      excludedCommands = [
        "circleci *"
        "docker *"
        "gh *"
        "jj pr-create *"
        "stakk *"
      ];
      filesystem.allowWrite = [
        "${config.xdg.cacheHome}/cabal"
        "${config.xdg.cacheHome}/nix"
        "${config.xdg.cacheHome}/treefmt"
        "${config.xdg.stateHome}/cabal"
      ];
      network.allowUnixSockets = [ "/nix/var/nix/daemon-socket/socket" ];
    };
  };
}
