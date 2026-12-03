# Edit this configuration file to define what should be installed on
# your system. Help is available in the configuration.nix(5) man page, on
# https://search.nixos.org/options and in the NixOS manual (`nixos-help`).

{ pkgs, lib, ... }:
{
  imports = [
    # Include the results of the hardware scan.
    ./hardware-configuration.nix
    ./cachix.nix
  ];

  # Use the systemd-boot EFI boot loader.
  boot.loader.systemd-boot.enable = true;
  boot.loader.efi.canTouchEfiVariables = true;
  boot.binfmt.emulatedSystems = [ "aarch64-linux" ];

  # Set your time zone.
  services.timesyncd.enable = true;
  time.timeZone = "Asia/Yekaterinburg";

  i18n.defaultLocale = "en_US.UTF-8";

  my-nixos = {
    nix.enable = true;
    sudo.enable = true;
    polkit.enable = true;
    memory.enable = lib.mkDefault true;

    pipewire.enable = true;
    podman.enable = true;

    keyd.enable = true;
    regreet.enable = true;
    stylix.enable = true;
    keys-usb.enable = true;
    battery-notification.enable = true;
    battery-notification.threshold = 20;
    firewall.enable = true;
    networkmanager.enable = true;
    xray-client.enable = true;
  };

  environment.variables.RUSTICL_ENABLE = "radeonsi";
  hardware.graphics = {
    enable = true;
    extraPackages = with pkgs; [
      mesa.opencl # Enables Rusticl (OpenCL) support
    ];
  };

  services.logind.settings.Login = {
    HandleLidSwitch = "ignore";
    HandleLidSwitchExternalPower = "ignore";
    HandleLidSwitchDocked = "ignore";
    HandlePowerKey = "suspend";
    HandlePowerKeyLongPress = "poweroff";
  };

  programs.steam.enable = true;
  programs.dconf.enable = true; # Needed for home-manager
  programs.niri.enable = true;
  programs.nix-ld.enable = true;
  services.fstrim.enable = true;
  services.locate.enable = true;
  environment.systemPackages = with pkgs; [
    (emacs.override {
      withNativeCompilation = true;
      withPgtk = true;
    })
    cachix
    cryptsetup
  ];

  networking.hosts = {
    "10.0.0.7" = [ "coral-01" ];
    "10.0.0.9" = [ "hailo-01" ];
    "10.0.0.6" = [ "jetson-01" ];
    "10.0.0.3" = [ "minik" ];
  };
  networking.hostName = "laptop";
  networking.networkmanager.enable = true;
  networking.networkmanager.wifi.powersave = true;
  users.users.pavel = {
    isNormalUser = true;
    extraGroups = [
      "wheel"
      "networkmanager"
    ];
    packages = [ ];
  };

  # Copy the NixOS configuration file and link it from the resulting system
  # (/run/current-system/configuration.nix). This is useful in case you
  # accidentally delete configuration.nix.
  # system.copySystemConfiguration = true;

  # This option defines the first version of NixOS you have installed on this particular machine,
  # and is used to maintain compatibility with application data (e.g. databases) created on older NixOS versions.
  #
  # Most users should NEVER change this value after the initial install, for any reason,
  # even if you've upgraded your system to a new NixOS release.
  #
  # This value does NOT affect the Nixpkgs version your packages and OS are pulled from,
  # so changing it will NOT upgrade your system - see https://nixos.org/manual/nixos/stable/#sec-upgrading for how
  # to actually do that.
  #
  # This value being lower than the current NixOS release does NOT mean your system is
  # out of date, out of support, or vulnerable.
  #
  # Do NOT change this value unless you have manually inspected all the changes it would make to your configuration,
  # and migrated your data accordingly.
  #
  # For more information, see `man configuration.nix` or https://nixos.org/manual/nixos/stable/options#opt-system.stateVersion .
  system.stateVersion = "25.11"; # Did you read the comment?
}
