{ inputs, ... }:
{
  flake.nixosModules.programs-docker =
    {
      config,
      pkgs,
      ...
    }:
    {
      imports = [
        inputs.emacs-flake.nixosModules.eca-docker-proxy
        inputs.gakode.nixosModules.docker-proxy
      ];

      virtualisation = {
        podman.enable = true;
        docker = {
          enable = true;
          logDriver = "json-file";
          daemon.settings = {
            data-root = "/opt/docker";
          };
          rootless = {
            enable = true;
            setSocketVariable = true;
          };
        };
      };
      environment.systemPackages = with pkgs; [
        docker-compose
      ];
      services = {
        eca-docker-proxy = {
          enable = config.environment.desktop.develop;
          users = [ "merrinx" ];
        };
        gakode-docker-proxy = {
          enable = config.environment.desktop.enable && config.environment.desktop.develop;
          users = [ "merrinx" ];
        };
      };
    };
}
