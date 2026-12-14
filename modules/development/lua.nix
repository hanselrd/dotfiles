{
  modules.home.development-lua = { pkgs, ... }: {
    home.packages = with pkgs; [
      emmylua-ls
      lua
      luarocks
      stylua
    ];
  };
}
