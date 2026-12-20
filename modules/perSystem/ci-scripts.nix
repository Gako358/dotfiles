{ lib, ... }:
{
  perSystem =
    { pkgs, ... }:
    let
      posixAwk = pkgs.writeShellScriptBin "awk" ''exec ${pkgs.gawk}/bin/gawk --posix "$@"'';
    in
    {
      checks.ci-scripts =
        pkgs.runCommand "ci-scripts"
          {
            src = lib.fileset.toSource {
              root = ../../.github/scripts;
              fileset = ../../.github/scripts;
            };
            nativeBuildInputs = [
              pkgs.jq
              pkgs.git
            ];
          }
          ''
            export PATH=${posixAwk}/bin:$PATH
            export HOME=$TMPDIR/home
            cp -r "$src" scripts
            chmod -R u+w scripts
            find scripts -name '*.sh' -exec chmod u+x {} +
            patchShebangs scripts
            bash scripts/tests/run.sh
            touch "$out"
          '';
    };
}
