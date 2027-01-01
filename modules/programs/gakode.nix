_: {
  flake.homeModules.programs-gakode =
    {
      lib,
      config,
      osConfig,
      inputs,
      pkgs,
      ...
    }:
    let
      inherit (osConfig.environment) desktop;
      inherit (config.home) homeDirectory;
      inherit (config.programs.merrinx-emacs) eca;
    in
    {
      imports = [ inputs.gakode.homeModules.default ];

      config = lib.mkIf (desktop.enable && desktop.develop) {
        programs.gakode = {
          enable = true;
          claude.package = pkgs.claude-code;
          # The module would persist .cache/nix-mcp, which emacs-flake already
          # does, and impermanence rejects duplicate directories.
          persistence = false;
          nixMcp = {
            enable = true;
            inherit (eca.nixMcp)
              roots
              rootParents
              maxConcurrentJobs
              slice
              ;
          };
          ghMcp = {
            enable = true;
            inherit (eca.ghMcp) owners;
          };
          dockerMcp.enable = true;
          mugge.enable = config.services.mugge-chat.enable;
          notes = {
            enable = true;
            directory = "${homeDirectory}/Documents/notes";
          };
          reviewStandardsFile = "${homeDirectory}/Projects/gakode/assets/skills/review-standards/SKILL.md";
          projects.discover = [
            "${homeDirectory}/Projects"
            "${homeDirectory}/Sources"
          ];
        };

        home.persistence."/persist/".directories = [
          ".cache/gakode-jail"
          {
            directory = ".local/state/gakode";
            mode = "0700";
          }
        ];
      };
    };
}
