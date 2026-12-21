{ self, lib, ... }: {
  lib = {
    systems = [
      "aarch64-darwin"
      "aarch64-linux"
      # "x86_64-darwin"
      "x86_64-linux"
    ];

    eachSystem = lib.genAttrs self.lib.systems;
  };

  tests = {
    test-eachSystem = {
      expr = self.lib.eachSystem (_: { });
      expected = {
        aarch64-darwin = { };
        aarch64-linux = { };
        x86_64-linux = { };
      };
    };
    test-eachSystem-test = {
      expr = self.lib.eachSystem (_: {
        test = { };
      });
      expected = {
        aarch64-darwin.test = { };
        aarch64-linux.test = { };
        x86_64-linux.test = { };
      };
    };
  };
}
