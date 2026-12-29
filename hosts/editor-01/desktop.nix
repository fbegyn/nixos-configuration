# XFCE over RDP. xrdp starts its own X server per session, so
# services.xserver.enable stays off and the VM console remains a plain tty.
# Port 3389 is opened on tailscale0 only, in configuration.nix.
{ pkgs, ... }:

{
  imports = [
    ../../common/fonts.nix
  ];

  services.xserver.desktopManager.xfce = {
    enable = true;
    enableScreensaver = false; # the RDP login already guards the session
  };

  services.xrdp = {
    enable = true;
    # Same command as the XFCE module's own X11 session.
    defaultWindowManager = "${pkgs.runtimeShell} ${pkgs.xfce4-session.xinitrc}";
  };

  # XFCE enables gnome-keyring, whose ssh agent conflicts with users/francis/ssh.nix.
  services.gnome.gcr-ssh-agent.enable = false;

  # Software rendering, there is no GPU.
  hardware.graphics.enable = true;

  # Firefox ignores security.pki, see profiles/workstation.nix.
  programs.firefox = {
    enable = true;
    policies.Certificates.Install = [ "${../../pki/begyn-internal-root.crt}" ];
  };
}
