{ lib, nixconfig, ... }:
let
  secrets = import ../secrets/clover-secrets.nix;

  identities =
    map (x: {
      condition = "hasconfig:remote.*.url:${x.condition}";
      email = x.email;
    }) secrets.git_remotes_emails
    ++ map (x: {
      condition = "gitdir:${x.condition}";
      email = x.email;
    }) secrets.git_folders_emails;
in
{
  # Quirks are declared per flake; a namespace publishes aspects, not routes.
  den.quirks.git-identity = {
    description = "Per-user git identity";
  };

  den.aspects.clover = {
    includes = [
      nixconfig.cli
      nixconfig.devops
      nixconfig.direnv
      nixconfig.git
      nixconfig.ssh
    ];

    homeManager = {
      programs.fish.enable = true;
    };

    git-identity = [
      (
        {
          name = secrets.git_username;
          inherit identities;
        }
        // lib.optionalAttrs (secrets ? github_user) {
          github = secrets.github_user;
        }
      )
    ];
  };
}
