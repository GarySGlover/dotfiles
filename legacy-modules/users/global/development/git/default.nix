{
  config,
  pkgs,
  ...
}:
let
  secrets = import ../../../../../secrets/${config.home.username}-secrets.nix;

  # List of { url; insteadOf; } pairs, e.g. to rewrite an HTTPS remote to an
  # SSH one so git operations use SSH auth (keys/agent) instead of a
  # credential helper / secondary auth method. Optional per-user secret.
  urlRewrites = secrets.git_url_rewrites or [ ];
  urlRewriteSettings = builtins.listToAttrs (
    map (rewrite: {
      name = rewrite.url;
      value = {
        insteadOf = rewrite.insteadOf;
      };
    }) urlRewrites
  );
in
{
  config = {
    xdg.configFile = {
      "git/hooks/pre-commit" = {
        text = ''
          #!/usr/bin/env bash
          # start templated
          INSTALL_PYTHON=python3
          ARGS=(hook-impl --config=.pre-commit-config.yaml --hook-type=pre-commit --skip-on-missing-config)
          # end templated

          HERE="$(cd "$(dirname "$0")" && pwd)"
          ARGS+=(--hook-dir "$HERE" -- "$@")

          exec /usr/bin/env pre-commit "''${ARGS[@]}"
        '';
        executable = true;
      };
      "git/hooks/post-clone" = {
        text = ''
          #!/bin/bash

          # Change to the directory of the cloned repository
          cd "$1"

          # Check if it's a bare repository
          if [ -d ".git" ]; then
              echo "This is not a bare repository. Exiting..."
              exit 0
          fi

          # Delete all local branches except master/main
          git for-each-ref --format='%(refname:short)' refs/heads | xargs -n 1 git branch -D

        '';
        executable = true;
      };
      "git/.git-credentials" = {
        text = builtins.concatStringsSep "\n" secrets.git_creds;
      };
    };

    home.packages = with pkgs; [
      pre-commit
    ];

    programs.git = {
      enable = true;
      settings = {
        core.hooksPath = "${config.xdg.configHome}/git/hooks";
        credential.helper = [
          "!f() { \
            user=$(az account show --query user.name -o tsv | sed 's/@.*//'); \
            pass=$(az account get-access-token --resource 499b84ac-1321-427f-aa17-267ca6975798 --query accessToken -o tsv); \
            echo \"username=$user\"; \
            echo \"password=$pass\"; \
          }; f"
        ];
        url = urlRewriteSettings;
      };
    };
  };
}
