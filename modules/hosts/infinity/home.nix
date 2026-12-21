{ self, ... }: {
  modules.home.home-infinity-delacruz = {
    imports = [
      # self.modules.home.integration-agenix
      self.modules.home.integration-nix-index-database
      self.modules.home.integration-stylix

      self.modules.home.common
      self.modules.home.locale-en-us-utf-8
      self.modules.home.package-set-base
      self.modules.home.time-zone-america-new-york
      self.modules.home.user-delacruz
      self.modules.home.virtualisation-docker

      # self.modules.home.program-ccache
      # self.modules.home.program-cmake
      # self.modules.home.program-codex
      # self.modules.home.program-ranger
      # self.modules.home.program-rofi
      self.modules.home.program-bash
      self.modules.home.program-bat
      self.modules.home.program-btop
      self.modules.home.program-claude-code
      self.modules.home.program-delta
      self.modules.home.program-eza
      self.modules.home.program-fastfetch
      self.modules.home.program-fzf
      self.modules.home.program-gdb
      self.modules.home.program-gh-delacruz
      self.modules.home.program-git-delacruz
      self.modules.home.program-home-manager
      self.modules.home.program-htop
      self.modules.home.program-lldb
      self.modules.home.program-neovim-delacruz
      self.modules.home.program-nh
      self.modules.home.program-nix-index
      self.modules.home.program-oh-my-posh
      self.modules.home.program-opencode
      self.modules.home.program-ripgrep
      self.modules.home.program-ssh
      self.modules.home.program-tmux
      self.modules.home.program-worktrunk
      self.modules.home.program-zoxide
      self.modules.home.program-zsh

      # self.modules.home.development-cpp
      # self.modules.home.development-haskell
      # self.modules.home.development-javascript
      # self.modules.home.development-ocaml
      self.modules.home.development-go
      self.modules.home.development-java
      self.modules.home.development-nix
      self.modules.home.development-python
      self.modules.home.development-shell
    ];

    home.stateVersion = "26.05";
  };

  modules.nixos.home-infinity-delacruz = {
    home-manager.users.${self.lib.users.delacruz.username} = self.modules.home.home-infinity-delacruz;
  };

  homeConfigurations."${self.lib.users.delacruz.username}@infinity" =
    self.lib.mkHomeConfiguration "x86_64-linux" self.modules.home.home-infinity-delacruz;
}
