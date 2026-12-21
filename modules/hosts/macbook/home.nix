{ self, ... }: {
  modules.home.home-macbook-delacruz = {
    imports = [
      self.modules.home.common
      self.modules.home.locale-en-us-utf-8
      self.modules.home.package-set-base
      self.modules.home.time-zone-america-new-york
      self.modules.home.user-delacruz
    ];

    home.stateVersion = "26.05";
  };

  modules.darwin.home-macbook-delacruz = {
    home-manager.users.${self.lib.users.delacruz.username} = self.modules.home.home-macbook-delacruz;
  };

  homeConfigurations."${self.lib.users.delacruz.username}@macbook" =
    self.lib.mkHomeConfiguration "aarch64-darwin" self.modules.home.home-macbook-delacruz;
}
