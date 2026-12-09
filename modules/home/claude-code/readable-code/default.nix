{ inputs, pkgs, ... }:

let
  remindHook = pkgs.writeShellApplication {
    name = "remind-readable-code";
    runtimeInputs = [ pkgs.jq ];
    text = builtins.readFile ./remind.sh;
  };
in
{
  programs.claude-code = {
    settings.hooks.PreToolUse = [
      {
        matcher = "Edit|Write";
        hooks = [
          {
            type = "command";
            command = pkgs.lib.getExe remindHook;
          }
        ];
      }
    ];
    skills.readable-code = "${inputs.ivcota-skills}/build-products/readable-code";
  };
}
