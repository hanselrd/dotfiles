{
  modules.home.development-elixir = { pkgs, ... }: {
    home.packages = with pkgs; [
      elixir
      elixir-ls
    ];
  };
}
