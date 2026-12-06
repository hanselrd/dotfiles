{
  modules.home.development-nickel = { pkgs, ... }: {
    home.packages = with pkgs; [
      nickel
      nls
      topiary
    ];
  };
}
