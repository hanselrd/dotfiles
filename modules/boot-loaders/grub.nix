{ self, ... }: {
  modules.nixos.boot-loader-grub = {
    boot.loader.grub = {
      enable = true;
      # efiSupport = true;
      device = self.lib.builtins.getDevice "/boot";
      useOSProber = true;
    };
  };
}
