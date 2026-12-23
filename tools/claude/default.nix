{ config, lib, pkgs, mattpocock-skills, ... }:

with lib;
let
  cfg = config.local.claudeDesktop;
in {
  options = {
    local.claudeDesktop.enable = mkEnableOption "Claude Desktop";
  };

  config = mkMerge [
    {
      nixpkgs.config.allowUnfree = true;
      environment.systemPackages = [ pkgs.claude-code ];

      home-manager.users.jfelice.programs.claude-code = {
        enable = true;
        package = null; # Installed above.
        context = ./CLAUDE.md;
        # Merge into settings.json rather than owning it, as other settings
        # (work's) share the file and Claude Code writes to it.
        mutableSettings = true;
        settings = {
          theme = "dark";
          autoUpdatesChannel = "stable";
          statusLine = {
            type = "command";
            command = "${pkgs.jq}/bin/jq -r -f ${./statusline.jq}";
          };
          # Commands are written for bash's word splitting, not zsh's.
          env.CLAUDE_CODE_SHELL = "${pkgs.bashInteractive}/bin/bash";
          # `show-pr $PR |9 plumb -i`, which is checked a command at a time.
          permissions.allow = [
            "Bash(show-pr *)"
            "Bash(9 plumb *)"
            "Bash(gh pr *)"
          ];
        };
        plugins.mattpocock-skills = mattpocock-skills;
      };
    }
    (mkIf cfg.enable {
      environment.systemPackages = [ pkgs.claude-desktop-fhs ];
    })
  ];
}
