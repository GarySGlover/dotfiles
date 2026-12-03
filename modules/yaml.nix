{
  flake.aspects.yaml = {
    homeManager =
      { pkgs, ... }:
      {
        home.packages = with pkgs; [
          yq
          yaml-language-server
        ];
      };
  };
}
