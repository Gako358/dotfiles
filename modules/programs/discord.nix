_: {
  flake.homeModules.programs-discord =
    {
      osConfig,
      pkgs,
      lib,
      ...
    }:
    {
      config = lib.mkIf osConfig.environment.desktop.enable {
        home = {
          packages = [
            (pkgs.discord.override {
              unwrappedDiscord = pkgs.discord.unwrappedDiscord.overrideAttrs (old: {
                nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ pkgs.jq ];
                postInstall = (old.postInstall or "") + ''
                  tmp=$(mktemp)
                  jq --arg modules "$out/opt/Discord/modules" '. + {localModulesRoot: $modules, disableUpdater: true}' \
                    "$out/opt/Discord/resources/build_info.json" > "$tmp"
                  mv "$tmp" "$out/opt/Discord/resources/build_info.json"
                '';
              });
            })
          ];
          persistence."/persist/" = {
            directories = [
              ".config/discord"
            ];
          };
        };

        xdg.configFile = {
          "discord/settings.json" = {
            force = true;
            text = ''
              {
                "SKIP_HOST_UPDATE": true
              }
            '';
          };
        };
      };
    };
}
