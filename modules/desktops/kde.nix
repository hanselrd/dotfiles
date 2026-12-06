{
  modules.nixos.desktop-kde = {
    services.desktopManager.plasma6.enable = true;

    services.displayManager.sddm = {
      enable = true;
      # wayland.enable = true;
    };
  };
}
