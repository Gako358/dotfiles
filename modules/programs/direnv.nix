_: {
  flake.homeModules.programs-direnv = {
    programs = {
      direnv = {
        enable = true;
        nix-direnv.enable = true;
        stdlib = "nix_direnv_manual_reload";
      };
    };
    home.sessionVariables = {
      DIRENV_LOG_FORMAT = "";
    };
  };
}
