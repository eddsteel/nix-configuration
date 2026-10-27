{config, pkgs, lib, ...}:
let cfg = config.programs.xbar;
    mkXbarScript = {name, timer, script}: {
      ".config/swiftbar/plugins/${name}.${builtins.toString timer}.sh" = {
        text = ''#!${pkgs.bash}/bin/bash
        ${script}
        '';
        executable = true;
      };
    };
in with lib; {
  options.programs.xbar = {
    enable = mkEnableOption "XBar";
    widgets = mkOption {};
  };
  config = mkIf cfg.enable {
    home.packages = [pkgs.swiftbar];
    home.file = lib.attrsets.mergeAttrsList (builtins.map mkXbarScript cfg.widgets);
  };
}
