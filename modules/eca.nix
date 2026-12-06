{
  flake.aspects.editor.homeManager =
    {
      pkgs,
      inputs,
      config,
      ...
    }:
    let
      secrets = import ../secrets/${config.home.username}-secrets.nix;
    in
    {
      home.packages = [
        inputs.fourleafclover-nix-config.packages.${pkgs.stdenv.hostPlatform.system}.eca
      ];
      xdg.configFile."eca/config.json".text = ''
        {
          "providers": {
            "github-copilot": {
              "url": "api.enterprise.githubcopilot.com",
              "auth": {
                "url": "https://next-plc.ghe.com"
              }
            },
            "deepseek": {
              "api": "openai-chat",
              "url": "https://api.deepseek.com",
              "key": "${secrets.eca_deepseek_key}",
              "models": {
                "deepseek-chat": {},
                "deepseek-coder": {},
                "deepseek-reasoner": {}
              }
            }
          },
          "mcpServers": { }
          }
        }
      '';
    };
}
