{ self, lib, ... }:
let
  mkUser =
    args@{
      username ? "delacruz",
      name ? "Hansel De La Cruz",
      email ? "18725263+hanselrd@users.noreply.github.com",
      ghToken ? null,
      ghEnterpriseToken ? null,
      glabHost ? null,
      glabToken ? null,
    }:
    lib.mergeAttrsList [
      args
      {
        inherit
          username
          name
          email
          ghToken
          ghEnterpriseToken
          glabHost
          glabToken
          ;
      }
    ];
in
{
  lib = {
    users = {
      root = mkUser {
        username = "root";
        name = "root";
      };
      delacruz = mkUser { ghToken = lib.fileContents (self.outPath + "/secrets/gh-token"); };
      hansel-delacruz = mkUser {
        username = "hansel.delacruz";
        inherit (self.lib.users.delacruz)
          ghToken
          ghEnterpriseToken
          glabHost
          glabToken
          ;
      };
      delacruz-work = mkUser {
        email = lib.fileContents (self.outPath + "/secrets/work-email");
        glabHost = lib.fileContents (self.outPath + "/secrets/work-glab-host");
        glabToken = lib.fileContents (self.outPath + "/secrets/work-glab-token");
      };
      hansel-delacruz-work = mkUser {
        inherit (self.lib.users.hansel-delacruz) username;
        inherit (self.lib.users.delacruz-work)
          email
          ghToken
          ghEnterpriseToken
          glabHost
          glabToken
          ;
      };
    };

    eachUser =
      f:
      lib.concatMapAttrs (
        tag: user: lib.mapAttrs' (name: lib.nameValuePair "${name}-${tag}") (f user)
      ) self.lib.users;
  };

  tests = {
    test-eachUser = {
      expr = self.lib.eachUser (_: { });
      expected = { };
    };
    test-eachUser-test = {
      expr = self.lib.eachUser (_: {
        test = { };
      });
      expected = {
        test-root = { };
        test-delacruz = { };
        test-hansel-delacruz = { };
        test-delacruz-work = { };
        test-hansel-delacruz-work = { };
      };
    };
    test-eachUser-test0-test1 = {
      expr = self.lib.eachUser (_: {
        test0 = { };
        test1 = { };
      });
      expected = {
        test0-root = { };
        test0-delacruz = { };
        test0-hansel-delacruz = { };
        test0-delacruz-work = { };
        test0-hansel-delacruz-work = { };
        test1-root = { };
        test1-delacruz = { };
        test1-hansel-delacruz = { };
        test1-delacruz-work = { };
        test1-hansel-delacruz-work = { };
      };
    };
  };
}
