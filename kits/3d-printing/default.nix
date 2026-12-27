{ config, lib, ... }:

with lib;
{
  options = {
    local.kits._3d-printing.enable = mkEnableOption "3D Printing";
  };

  config = mkIf config.local.kits._3d-printing.enable {
    home-manager.users.jfelice.programs.claude-code.skills."3d-printing" = ./skills/3d-printing;
  };
}
