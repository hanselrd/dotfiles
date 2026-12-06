{
  modules.home.program-fzf = { config, ... }: {
    programs.fzf = {
      enable = true;
      tmux.enableShellIntegration = config.programs.tmux.enable;
    };
  };
}
