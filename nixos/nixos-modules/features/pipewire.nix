{ lib, ... }:
{
  services.pulseaudio.enable = false;
  security.rtkit.enable = lib.mkDefault true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    alsa.support32Bit = true;
    pulse.enable = true;
    # deprecated, use the pw-jack wrapper from pipewire.jack where necessary
    # jack.enable = true;
  };
}
