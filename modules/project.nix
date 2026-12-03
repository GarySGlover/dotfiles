{
  flake.aspects = {
    programming = {
      homeManager = {
        programs.git.signing.format = null;
      };
      nixos = { };
    };
  };
}
