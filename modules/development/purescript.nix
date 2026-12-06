{
  modules.home.development-purescript = { pkgs, ... }: {
    home.packages = with pkgs; [
      purescript
      spago
    ];
  };
}
