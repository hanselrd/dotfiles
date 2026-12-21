{ self, lib, ... }: {
  modules.home.home-work-delacruz-work = {
    imports = [
      # self.modules.home.integration-agenix
      self.modules.home.integration-stylix

      # self.modules.home.override-bash-to-zsh
      self.modules.home.common
      self.modules.home.locale-en-us-utf-8
      self.modules.home.package-set-base
      self.modules.home.secret-work
      self.modules.home.time-zone-america-new-york
      self.modules.home.user-delacruz-work

      self.modules.home.program-bash
      self.modules.home.program-bat
      self.modules.home.program-btop
      self.modules.home.program-ccache
      self.modules.home.program-delta
      self.modules.home.program-eza
      self.modules.home.program-fastfetch
      self.modules.home.program-fzf
      self.modules.home.program-gdb
      self.modules.home.program-git-delacruz-work
      self.modules.home.program-glab-delacruz-work
      self.modules.home.program-home-manager
      self.modules.home.program-htop
      self.modules.home.program-lldb
      self.modules.home.program-neovim-delacruz-work
      self.modules.home.program-nh
      self.modules.home.program-oh-my-posh
      self.modules.home.program-ripgrep
      self.modules.home.program-ssh
      self.modules.home.program-tmux
      self.modules.home.program-worktrunk
      self.modules.home.program-zoxide
      self.modules.home.program-zsh

      self.modules.home.development-cpp
      self.modules.home.development-java
      self.modules.home.development-python
      self.modules.home.development-shell
    ];

    dconf.enable = lib.mkForce false;

    home.stateVersion = "26.11";
  };

  modules.home.home-work-hansel-delacruz-work = {
    imports = [
      # self.modules.home.integration-agenix
      self.modules.home.integration-stylix

      # self.modules.home.override-bash-to-zsh
      self.modules.home.common
      self.modules.home.locale-en-us-utf-8
      self.modules.home.package-set-base
      self.modules.home.time-zone-america-new-york
      self.modules.home.user-hansel-delacruz-work

      self.modules.home.program-bash
      self.modules.home.program-bat
      self.modules.home.program-btop
      self.modules.home.program-ccache
      self.modules.home.program-delta
      self.modules.home.program-eza
      self.modules.home.program-fastfetch
      self.modules.home.program-fzf
      self.modules.home.program-gdb
      self.modules.home.program-git-hansel-delacruz-work
      self.modules.home.program-glab-hansel-delacruz-work
      self.modules.home.program-home-manager
      self.modules.home.program-htop
      self.modules.home.program-lldb
      self.modules.home.program-neovim-hansel-delacruz-work
      self.modules.home.program-nh
      self.modules.home.program-oh-my-posh
      self.modules.home.program-ripgrep
      self.modules.home.program-ssh
      self.modules.home.program-tmux
      self.modules.home.program-worktrunk
      self.modules.home.program-zoxide
      self.modules.home.program-zsh

      self.modules.home.development-cpp
      self.modules.home.development-java
      self.modules.home.development-python
      self.modules.home.development-shell
    ];

    dconf.enable = lib.mkForce false;

    home.stateVersion = "26.11";
  };

  homeConfigurations."${self.lib.users.delacruz-work.username}@work" =
    self.lib.mkHomeConfiguration "x86_64-linux" self.modules.home.home-work-delacruz-work;

  homeConfigurations."${self.lib.users.hansel-delacruz-work.username}@work" =
    self.lib.mkHomeConfiguration "x86_64-linux" self.modules.home.home-work-hansel-delacruz-work;
}
