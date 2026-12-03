{
  flake.aspects.environment.homeManager =
    { config, ... }:
    {
      niri.configFiles.environment.text = ''
        environment {
          DISPLAY ":0"
          XDG_CONFIG_HOME "${config.xdg.configHome}"
        }
      '';
    };
}
