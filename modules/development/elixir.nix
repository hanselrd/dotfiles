{
  modules.home.development-elixir = { pkgs, ... }: {
    home.packages = with pkgs; [
      beamPackages.expert
      elixir
    ];
  };
}
