{ self, lib, ... }: {
  modules.home.home-docker-root = {
    imports = [
      # self.modules.home.integration-agenix
      self.modules.home.integration-stylix

      # self.modules.home.override-bash-to-zsh
      self.modules.home.common
      self.modules.home.locale-en-us-utf-8
      self.modules.home.package-set-base
      self.modules.home.time-zone-america-new-york
      self.modules.home.user-root

      self.modules.home.program-bash
      self.modules.home.program-bat
      self.modules.home.program-btop
      self.modules.home.program-delta
      self.modules.home.program-eza
      self.modules.home.program-fastfetch
      self.modules.home.program-fzf
      self.modules.home.program-git-root
      self.modules.home.program-htop
      self.modules.home.program-nh
      self.modules.home.program-oh-my-posh
      self.modules.home.program-ssh
      self.modules.home.program-tmux
      self.modules.home.program-zoxide
      self.modules.home.program-zsh
    ];

    dconf.enable = lib.mkForce false;

    nix.settings.sandbox = lib.mkForce false;

    home.stateVersion = "26.05";
  };

  homeConfigurations."${self.lib.users.root.username}@docker" =
    self.lib.mkHomeConfiguration "x86_64-linux" self.modules.home.home-docker-root;
}
