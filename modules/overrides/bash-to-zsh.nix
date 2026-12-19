{ lib, ... }: {
  modules.home.override-bash-to-zsh = {
    programs.bash.profileExtra = lib.mkOrder 1500 ''
      if command -v zsh > /dev/null 2>&1; then
        export SHELL=$(command -v zsh)
        exec zsh -l
      fi
    '';
  };
}
