{
  modules.nixos.service-cockpit = {
    services.cockpit = {
      enable = true;
      openFirewall = true;
    };
  };
}
