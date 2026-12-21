{ self, lib, ... }: {
  modules.darwin.host-macbook = {
    imports = [
      self.modules.darwin.integration-home-manager
      self.modules.darwin.integration-stylix

      self.modules.darwin.common
    ];

    # TODO: source from hardware instead
    nixpkgs.hostPlatform = lib.mkDefault "aarch64-darwin";

    networking.hostName = "macbook";

    system.stateVersion = 7;
  };

  darwinConfigurations.macbook = self.lib.mkDarwinConfiguration self.modules.darwin.host-macbook;
}
