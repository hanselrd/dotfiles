{ self, lib, ... }: {
  lib = {
    mkApp' = drv: exeName: {
      type = "app";
      program = lib.getExe' drv exeName;
      meta.description = exeName;
    };

    mkApp = drv: self.lib.mkApp' drv drv.meta.mainProgram;
  };
}
