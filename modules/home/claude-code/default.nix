{
  config,
  inputs,
  pkgs,
  perSystem,
  ...
}:

{
  imports = [
    ./claude-powerline.nix
    ./mergetool.nix
    ./notify.nix
    ./serena.nix
  ];

  home.packages = [
    perSystem.llm-agents.ccusage
    perSystem.llm-agents.claude-desktop
    perSystem.llm-agents.skills
    pkgs.ripgrep
  ];

  programs.claude-code = {
    enable = true;
    package = perSystem.llm-agents.claude-code;
    context = ./context.md;
    settings = {
      attribution.sessionUrl = false;
      enabledPlugins = {
        "circleci@circleci-public-skills" = true;
        "claude-powerline@claude-powerline" = true;
        "claude-retrospective@bitwarden-marketplace" = true;
        "eli5@claude-community" = true;
      };
      extraKnownMarketplaces = {
        bitwarden-marketplace.source = {
          source = "github";
          repo = "bitwarden/ai-plugins";
        };
        circleci-public-skills.source = {
          source = "github";
          repo = "CircleCI-Public/skills";
        };
        claude-community.source = {
          source = "github";
          repo = "anthropics/claude-plugins-community";
        };
        claude-powerline.source = {
          source = "github";
          repo = "Owloops/claude-powerline";
        };
      };
      modelSettings.claude-opus-5-5.effortLevel = "high";
      permissions = {
        allow = [
          "Bash(gh discussion list:*)"
          "Bash(gh discussion view:*)"
          "Bash(gh issue list:*)"
          "Bash(gh issue view:*)"
          "Bash(gh pr checks:*)"
          "Bash(gh pr diff:*)"
          "Bash(gh pr list:*)"
          "Bash(gh pr view:*)"
          "Bash(gh release download:*)"
          "Bash(gh release list:*)"
          "Bash(gh release view:*)"
          "Bash(gh repo view:*)"
          "Bash(gh run list:*)"
          "Bash(gh run view:*)"
          "Bash(gh run watch:*)"
          "Bash(gh search:*)"
          "Bash(gh workflow list:*)"
          "Bash(gh workflow view:*)"
          "WebFetch(domain:api.github.com)"
          "WebFetch(domain:deepwiki.com)"
          "WebFetch(domain:discourse.nixos.org)"
          "WebFetch(domain:docs.github.com)"
          "WebFetch(domain:docs.jj-vcs.dev)"
          "WebFetch(domain:gist.github.com)"
          "WebFetch(domain:github.com)"
          "WebFetch(domain:nix-community.github.io)"
          "WebFetch(domain:nix.dev)"
          "WebFetch(domain:nixos.org)"
          "WebFetch(domain:nixos.wiki)"
          "WebFetch(domain:raw.githubusercontent.com)"
          "WebFetch(domain:stackoverflow.com)"
          "WebFetch(domain:wiki.nixos.org)"
          "WebSearch"
        ];
        ask = [
          "Bash(dangerouslyDisableSandbox:true)"
        ];
      };
      sandbox = {
        enabled = true;
        excludedCommands = [
          "circleci *"
          "docker *"
          "gh *"
          "stakk *"
        ];
        filesystem.allowWrite = [
          "${config.xdg.cacheHome}/cabal"
          "${config.xdg.cacheHome}/nix"
          "${config.xdg.stateHome}/cabal"
        ];
        network.allowUnixSockets = [ "/nix/var/nix/daemon-socket/socket" ];
      };
      statusLine = {
        type = "command";
        command = pkgs.lib.getExe pkgs.claude-powerline;
      };
    };
    skills = {
      commit = ./skills/commit;
      find-skills = "${inputs.vercel-skills}/skills/find-skills";
      grill-me = "${inputs.mattpocock-skills}/skills/productivity/grill-me";
      grilling = "${inputs.mattpocock-skills}/skills/productivity/grilling";
      handoff = "${inputs.mattpocock-skills}/skills/productivity/handoff";
      japanese-tech-writing = "${inputs.japanese-tech-writing}";
      jujutsu = ./skills/jujutsu;
      nix = ./skills/nix;
      nixpkgs-contribution = ./skills/nixpkgs-contribution;
      readable-code = "${inputs.ivcota-skills}/build-products/readable-code";
      skill-creator = "${inputs.anthropics-skills}/skills/skill-creator";
    };
  };

  programs.git.ignores = [ "/.claude/settings.local.json" ];
}
