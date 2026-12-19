{ self, ... }: {
  modules.nixos.host-infinity = {
    imports = [
      ./_hardware-configuration.nix

      # self.modules.nixos.integration-agenix
      # self.modules.nixos.integration-disko
      # self.modules.nixos.integration-impermanence
      self.modules.nixos.integration-home-manager
      self.modules.nixos.integration-stylix

      self.modules.nixos.boot-loader-grub
      self.modules.nixos.common
      self.modules.nixos.home-infinity-delacruz
      self.modules.nixos.locale-en-us-utf-8
      self.modules.nixos.motd-delacruz
      self.modules.nixos.networking-networkmanager
      self.modules.nixos.samba-share-data-delacruz
      self.modules.nixos.time-zone-america-new-york
      self.modules.nixos.user-delacruz
      self.modules.nixos.virtualisation-docker
      self.modules.nixos.zram

      # self.modules.nixos.desktop-hyprland
      # self.modules.nixos.desktop-kde
      # self.modules.nixos.program-zsh
      self.modules.nixos.program-fuse
      self.modules.nixos.program-nix-ld

      # self.modules.nixos.service-cockpit
      # self.modules.nixos.service-xrdp
      # self.modules.nixos.service-xserver
      self.modules.nixos.service-fail2ban
      self.modules.nixos.service-openssh
      self.modules.nixos.service-qemu-guest
      self.modules.nixos.service-scx-loader
      self.modules.nixos.service-udisks2
    ];

    networking.hostName = "infinity";

    system.stateVersion = "26.05";
  };

  nixosConfigurations.infinity = self.lib.mkNixosConfiguration self.modules.nixos.host-infinity;
}
