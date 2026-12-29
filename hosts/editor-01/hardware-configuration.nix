# Proxmox VM: OVMF (UEFI, no pre-enrolled Secure Boot keys), CPU type "host"
# (needed for nested VMs), VirtIO SCSI disk and VirtIO network.
{ modulesPath, ... }:

{
  imports = [
    (modulesPath + "/profiles/qemu-guest.nix")
  ];

  boot.loader.systemd-boot.enable = true;
  boot.loader.efi.canTouchEfiVariables = true;
  boot.initrd.availableKernelModules = [ "ahci" "sd_mod" "sr_mod" "xhci_pci" ];

  services.qemuGuest.enable = true;
  services.fstrim.enable = true;
  # A VM should never suspend; this also keeps XFCE's power manager out.
  powerManagement.enable = false;
}
