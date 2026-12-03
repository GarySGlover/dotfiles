{
  flake.aspects =
    { aspects, ... }:
    {
      programming = {
        includes = with aspects; [
          direnv
          go
          guix
          yaml
        ];
        homeManager = {
          fonts.fontconfig.enable = true;
        };
        nixos = { };
      };
    };
}
