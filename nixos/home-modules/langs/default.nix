{ config, util, ... }:
{
  imports = (
    util.gen-modules config
      [ "my" "langs" ]
      [
        ./erlang.nix
        ./lisp.nix
        ./rust.nix
        ./clojure.nix
        ./java.nix
        ./go.nix
        ./js.nix
      ]
  );
}
