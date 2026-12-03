{
  flake.aspects = {
    go.homeManager = { pkgs, ... }: {
      home.packages = with pkgs; [
        gopls
      ];
    };
  };
}
