{ pkgs, lib, options, ... }:

{
  config = lib.mkMerge [
    (if (builtins.hasAttr "launchd" options)
    then {
      # currently, this is manual
      # homebrew.casks = [ "firefox" ];
    }
    else {
      environment.systemPackages = with pkgs; [ firefox ];
    })
    {
      home-manager.users.jfelice = {
        home.packages = [ pkgs.local.firefox-tabs ];
        programs.claude-code.skills.firefox-tabs = ./skills/firefox-tabs;
      };
    }
  ];
}
