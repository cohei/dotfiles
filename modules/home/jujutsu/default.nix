{ pkgs, ... }:

{
  imports = [ ./stakk.nix ];

  # enable per repository with `jj config set --repo fsmonitor.backend watchman`
  home.packages = [ pkgs.watchman ];

  programs.jujutsu = {
    enable = true;
    settings = {
      aliases = {
        bud = [
          "new"
          "trunk()"
        ];
        d = [ "diff" ];
        grep = [
          "util"
          "exec"
          "--"
          "fish"
          "--command"
          "grep $argv[1] (jj file list $argv[2])"
        ];
        l = [
          "log"
          "--template"
          "my_log_oneline"
        ];
        la = [
          "l"
          "--revision"
          "all()"
        ];
        log-search = [
          "util"
          "exec"
          "--"
          "fish"
          "--command"
          "jj l --revision 'description(substring:\"'$argv[1]'\")' $argv[2..]"
        ];
        ls = [
          "l"
          "--limit"
          "20"
        ];
        megamerge = [
          "rebase"
          "--after"
          "fork_point(megamerge-)"
          "--before"
          "megamerge"
          "--revision"
        ];
        p = [
          "show"
          "@-"
        ];
        pr-create = [
          "util"
          "exec"
          "--"
          "fish"
          "--command"
          "jj-pr-create $argv"
        ];
        retrunk = [
          "rebase"
          "--simplify-parents"
          "--destination"
          "trunk()"
        ];
      };
      hints.resolving-conflicts = false;
      merge-tools.difft.diff-args = [
        "--width=$width"
        "--color=always"
        "--display=inline"
        "$left"
        "$right"
      ];
      revset-aliases.megamerge = "heads(::@ & merges())";
      revsets.bookmark-advance-to = "@-";
      templates.draft_commit_description = ''
        concat(
          builtin_draft_commit_description,
          "\nJJ: ignore-rest\n",
          diff.git(),
        )
      '';
      template-aliases.my_log_oneline = "my_log_oneline(self)";
      template-aliases."my_log_oneline(commit)" = ''
        if(commit.root(),
          format_root_commit(commit),
          label(
            separate(" ",
              if(commit.current_working_copy(), "working_copy"),
              if(commit.immutable(), "immutable", "mutable"),
              if(commit.conflict(), "conflicted"),
            ),
            separate(" ",
              format_short_change_id_with_change_offset(commit),
              surround("(", ")",
                separate(", ",
                  commit.bookmarks(),
                  commit.tags(),
                  commit.working_copies(),
                  if(commit.divergent(), format_short_commit_id(commit.commit_id())),
                )
              ),
              format_commit_labels(commit),
              if(config("ui.show-cryptographic-signatures").as_boolean(),
                format_short_cryptographic_signature(commit.signature())
              ),
              if(commit.empty(), empty_commit_marker),
              if(commit.description(),
                commit.description().first_line(),
                label(if(commit.empty(), "empty"), description_placeholder),
              ),
            ) ++ "\n",
          )
        )
      '';
      ui.default-command = "l";
      user = {
        email = "a.d.xvii.kal.mai@gmail.com";
        name = "TANIGUCHI Kohei";
      };
    };
  };

  programs.fish = {
    functions = {
      d = "if jj root &> /dev/null; jj show $argv; else; git d $argv; end";
      jj-pr-create = builtins.readFile ./jj-pr-create.fish;
      s = "if jj root &> /dev/null; jj status $argv; else; git s $argv; end";
    };
    shellAbbrs = {
      j = "jj";
      jla = "jj la";
      jls = "jj ls";
      jp = "jj p";
    };
  };

  programs.mergiraf.enableJujutsuIntegration = true;
}
