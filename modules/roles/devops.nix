{
  flake.aspects =
    { aspects, ... }:
    {
      devops = {
        includes = with aspects; [
          azure
          kubernetes
          terraform
        ];
        homeManager = { };
        nixos = { };
      };
    };
}
