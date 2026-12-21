let
  lock = builtins.fromJSON (builtins.readFile ../../flake.lock);
in
import ((builtins.fetchTree lock.nodes.${lock.nodes.root.inputs.nixpkgs}.locked).outPath + "/lib")
