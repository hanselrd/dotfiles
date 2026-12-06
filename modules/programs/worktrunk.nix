{ lib, ... }: {
  modules.home.program-worktrunk =
    { config, pkgs, ... }:
    let
      git = lib.getExe pkgs.git;
      wt = lib.getExe pkgs.worktrunk;
    in
    {
      programs.worktrunk = {
        enable = true;
        enableBashIntegration = config.programs.bash.enable;
        enableZshIntegration = config.programs.zsh.enable;
        claudeCodeIntegration.enable = config.programs.claude-code.enable;
        settings = {
          skip-commit-generation-prompt = true;
          skip-shell-integration-prompt = true;
          merge = {
            commit = false;
            squash = false;
          };
          worktree-path = "{% if repo_path | basename in ['.git', '.bare'] %}{{ repo_path }}/../{{ branch | sanitize }}{% else %}{{ repo_path }}/../{{ repo }}.{{ branch | sanitize }}{% endif %}";
          aliases = {
            up = ''
              ${git} fetch --all --prune; ${wt} step for-each -- sh -c '
              ${git} rev-parse --verify -q @{u} >/dev/null || exit 0
              g=$(${git} rev-parse --git-dir)
              rebasing() { test -d "$g/rebase-merge" || test -d "$g/rebase-apply"; }
              rebasing && exit 0
              ${git} diff --quiet HEAD || { ${git} merge --ff-only --no-autostash @{u}; exit 0; }
              ${git} rebase @{u} --no-autostash || { rebasing || exit 0; ${git} rebase --abort; }
              '
            '';
          };
        };
      };

      programs.git.settings.worktrunk.hints = {
        skip-bare-repo-prompt = true;
      };
    };
}
