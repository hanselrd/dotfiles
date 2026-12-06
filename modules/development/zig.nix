{
  modules.home.development-zig = { pkgs, ... }: {
    home.packages = with pkgs; [
      zigpkgs.master
      zls
    ];
  };
}
