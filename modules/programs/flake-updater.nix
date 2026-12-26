{ inputs, ... }:
{
  flake.nixosModules.programs-flake-updater =
    { config, pkgs, ... }:
    {
      imports = [ inputs.flake-updater.nixosModules.default ];

      services.flake-updater = {
        inherit (config.environment.desktop) enable;
        # A layer surface without anchors is centered; window rules do not apply to it.
        panelPackage =
          inputs.flake-updater.packages.${pkgs.stdenv.hostPlatform.system}.flake-updater-panel.overrideAttrs
            {
              postPatch = ''
                substituteInPlace UpdaterPanel.qml \
                  --replace-fail "    anchors.top: true" "" \
                  --replace-fail "    anchors.right: true" "" \
                  --replace-fail "    margins.top: theme.spacingLarge" "" \
                  --replace-fail "    margins.right: theme.spacingLarge" ""
              '';
            };
        settings = {
          checkout = config.programs.nh.flake;
          branch = "main";
        };
      };
    };

  flake.homeModules.programs-flake-updater =
    { lib, osConfig, ... }:
    {
      home.persistence."/persist/" = lib.mkIf osConfig.services.flake-updater.enable {
        directories = [ ".local/state/flake-updater" ];
      };
    };
}
