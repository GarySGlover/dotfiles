{
  flake.aspects.docker.homeManager = { pkgs, ... }: {
    home.packages = with pkgs; [
      docker-language-server
    ];
  };
}
