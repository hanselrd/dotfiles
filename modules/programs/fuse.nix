{
  modules.nixos.program-fuse = {
    programs.fuse = {
      enable = true;
      userAllowOther = true;
    };
  };
}
