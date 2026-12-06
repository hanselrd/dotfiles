{
  modules.home.development-cpp = { pkgs, ... }: {
    home.packages = with pkgs; [
      bear
      clang-tools
      compiledb
      emscripten
      gcc
      llvm
      meson
    ];
  };
}
