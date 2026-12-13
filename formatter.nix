{ pkgs }:

pkgs.treefmt.withConfig {
  runtimeInputs = [
    pkgs.actionlint
    pkgs.deadnix
    pkgs.hadolint
    pkgs.nixfmt
  ];

  settings = {
    formatter = {
      actionlint = {
        command = "actionlint";
        # actionlint doesn't know `queue`, which GitHub added to `concurrency` in 2026-05
        # (https://github.com/rhysd/actionlint/issues/657).
        options = [
          "-ignore"
          ''unexpected key "queue" for "concurrency" section''
        ];
        includes = [ ".github/workflows/*.yml" ];
      };
      deadnix = {
        command = "deadnix";
        options = [ "--edit" ];
        includes = [ "*.nix" ];
        priority = 1;
      };
      hadolint = {
        command = "hadolint";
        includes = [ "Dockerfile" ];
      };
      nixfmt = {
        command = "nixfmt";
        includes = [ "*.nix" ];
        priority = 2;
      };
    };
  };
}
