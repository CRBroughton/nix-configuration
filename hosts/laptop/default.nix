{
  pkgs,
  disko,
  ...
}:

{
  imports = [
    ./hardware.nix
    (disko + "/laptop.nix")

    # Personal
    ../../users/craig/flatpaks.nix
  ];

  boot.kernelPackages = pkgs.linuxPackages_zen;
  services.fwupd.enable = true;
  networking.networkmanager.enable = true;
  programs.fish.enable = true;
  security.sudo.wheelNeedsPassword = false;

  # macOS test VM (quickemu), see ~/code/nix-mac-vm/PLAN.md
  # macOS guests trip over unsupported MSRs without this
  boot.extraModprobeConfig = "options kvm ignore_msrs=1 report_ignored_msrs=0";
  users.users.craig.extraGroups = [ "kvm" ];

  environment.systemPackages = with pkgs; [
    pciutils
    usbutils
    libreoffice
    quickemu
  ];

  # Laptop power management
  services.power-profiles-daemon.enable = true;

  # Modules
  modules.gnome = {
    enable = true;
    apps.baseApplications = true;
  };
  modules.tailscale.enable = true;
  modules.ssh.enable = true;
  modules.vpn.enable = true;
  modules.flatpak.enable = true;
  modules.yubikey.enable = true;
  modules.development.enable = true;
  modules.gaming.enable = true;
  modules.gamingEmulation.enable = true;
  modules.autoUpgrade.enable = true;
  modules.taskReminder = {
    enable = true;
    tasks = [
      { every = 1;      task = "Check the sink for dishes"; }
      { time = "12:00"; task = "Lunch time!"; }
      { time = "21:30"; task = "Check the doors are locked and the PC is off"; }
    ];
  };
  modules.monitoringNode.enable = true;
  modules.mFlasher.enable = true;
  modules.shell.enable = true;
  modules.git.enable = true;
  modules.terminal.enable = true;
  modules.media.enable = true;
  modules.editors.vscode.enable = true;
  modules.editors.neovim.enable = true;
  modules.editors.zed.enable = true;
  modules.browsers.zen.enable = true;
  modules.albionOnline.enable = true;
  modules.battlenet.enable = true;
}
