{ lib, pkgs, ... }:

{
  # The plugin's hooks and band run `node` from the PATH Claude Code passes them.
  # `apply` wraps whatever package is configured; setting `package` from itself would recurse.
  options.programs.claude-code.package = lib.mkOption {
    apply =
      claude-code:
      pkgs.symlinkJoin {
        inherit (claude-code) pname version meta;
        paths = [ claude-code ];
        nativeBuildInputs = [ pkgs.makeWrapper ];
        postBuild = ''
          wrapProgram $out/bin/claude --suffix PATH : ${pkgs.nodejs}/bin
        '';
      };
  };

  config.programs.claude-code.settings = {
    enabledPlugins."ponytail@ponytail" = true;
    extraKnownMarketplaces.ponytail.source = {
      source = "github";
      repo = "DietrichGebert/ponytail";
    };
  };
}
