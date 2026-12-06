{
  modules.home.development-lua = { pkgs, ... }: {
    home.packages = with pkgs; [
      lua
      lua-language-server
      luarocks
      stylua
    ];
  };
}
