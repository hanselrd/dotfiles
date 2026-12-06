{
  modules.nixos.service-qemu-guest = {
    services.qemuGuest.enable = true;
  };
}
