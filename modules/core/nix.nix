{
  flake.aspects.core = {
    homeManager =
      { pkgs, ... }:
      {
        home.packages = with pkgs; [
          deadnix
          manix
          nh
          nix-index
          nix-tree
          nixd
          nixfmt
        ];
      };
    nixos = { };
  };
}
