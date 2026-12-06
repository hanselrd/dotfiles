{
  modules.nixos.service-udisks2 = {
    services.udisks2 = {
      enable = true;
      mountOnMedia = true;
    };
  };
}
