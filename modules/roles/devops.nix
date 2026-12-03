{
  flake.aspects =
    { aspects, ... }:
    {
      devops = {
        includes = with aspects; [
          azure
          docker
          kubernetes
          terraform
        ];
        homeManager = { };
        nixos = { };
      };
    };
}
