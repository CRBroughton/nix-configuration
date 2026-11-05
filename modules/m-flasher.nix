# M-Flasher (github.com/jvitkauskas/m-flasher): back up and reflash an M-VAVE FM-1 / SMK-37
# from the JieLi chip's USB download mode, and install m-bootloader.
#
# The binary isn't packaged here: the release tarball's m-flasher runs as-is under nix-ld
# (it needs only libc, libm and libgcc_s). This module sets up what its README asks of the system:
#   - the SCSI generic driver, which it reaches download mode through (/dev/sg*);
#   - its udev rule (70-m-flasher.rules), so the user at the seat can reach the unit without root.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.mFlasher;

  # JieLi download mode (USB disk "WL82 UBOOT1.00", 4C4A:8057). As its own 70- file, not
  # services.udev.extraRules: those land in 99-local.rules, after 73-seat-late.rules turns
  # TAG+="uaccess" into the user's ACL, so the tag would come too late to do anything.
  rules = pkgs.writeTextFile {
    name = "m-flasher-udev-rules";
    destination = "/etc/udev/rules.d/70-m-flasher.rules";
    text = ''
      SUBSYSTEM=="scsi_generic", ATTRS{idVendor}=="4c4a", ATTRS{idProduct}=="8057", TAG+="uaccess"
      SUBSYSTEM=="usb", ATTR{idVendor}=="4c4a", ATTR{idProduct}=="8057", TAG+="uaccess"
    '';
  };
in
{
  options.modules.mFlasher.enable = lib.mkEnableOption "M-Flasher's udev rule and the sg driver";

  config = lib.mkIf cfg.enable {
    boot.kernelModules = [ "sg" ];
    services.udev.packages = [ rules ];
  };
}
