# My Fedora Setup

Fully automated installation: boot the Fedora Everything iso, download
the install script, run it, reboot into a working environment.

## Preparation

### Download the Everything iso

https://alt.fedoraproject.org/

### Create bootable USB key

```bash
dd bs=4M if=/path/to/Fedora-Everything-netinst-x86_64-XYZ.iso of=/dev/sdx status=progress && sync
```

### Turn off Secure Boot in BIOS

## Installation

Download and run the install script. Edit the variables at the top of
the script first if needed (disk, hostname, user, timezone, passwords,
interfaces, iwlwifi firmware):

```bash
curl -O https://raw.githubusercontent.com/peterwu/dotfiles/master/install/fedora-install.sh
vi fedora-install.sh   # optional: adjust configuration
bash fedora-install.sh
```

The script performs, non-interactively:

1. **Partitioning** — GPT with a 512M EFI boot partition and BTRFS for
   the rest
2. **File systems** — FAT32 `/boot/efi`, BTRFS root with `@`, `@home`,
   `@var` subvolumes (zstd compression)
3. **Bootstrap** — `@minimal-environment` via dnf installroot, SELinux
   disabled with relabel on first boot
4. **Boot** — grub removed, systemd-boot installed
5. **User** — `peter` in `wheel` (doas permits wheel by default), root
   password set with forced change at first login
6. **Networking** — NetworkManager removed; iwd with built-in network
   configuration, systemd-networkd (wired + wireless),
   systemd-resolved; iwlwifi firmware copied from the live image
7. **Desktop** — Xorg, herbstluftwm, kitty, feh, picom, dunst,
   xsecurelock, PipeWire audio, graphical target on boot
8. **Software** — vim, emacs, firefox, ibus with libpinyin, noto fonts
9. **Misc** — idle suspend, usb wakeup disabled, backlight udev rule,
   numlock service, `welcome`/`startx` scripts in `/usr/local/bin`

## Reboot

```bash
reboot
```

After rebooting, log in as the configured user and connect to wifi:

```bash
iwctl station wlp4s0 connect [SSID]
```

## Post-install

Manual steps not covered by the script.

### Enable personal and rpmfusion repos

```bash
dnf copr enable peterwu/rendezvous
dnf install https://mirrors.rpmfusion.org/free/fedora/rpmfusion-free-release-$(rpm -E %fedora).noarch.rpm https://mirrors.rpmfusion.org/nonfree/fedora/rpmfusion-nonfree-release-$(rpm -E %fedora).noarch.rpm
```

### Add the user to the video group

```bash
usermod -a -G video $USER
```

### Pair bluetooth devices

```bash
bluetoothctl
# scan on
# pair {BT_MAC_ADDRESS}
# connect {BT_MAC_ADDRESS}
# trust {BT_MAC_ADDRESS}
```

### Extra browsers (optional)

- chromium: `dnf install chromium`
- google-chrome-stable and microsoft-edge-stable: add their yum repos
  (see the google-chrome / microsoft-edge repo files at
  https://dl.google.com/linux and https://packages.microsoft.com)

### Plymouth theme (optional)

```bash
dnf install plymouth-system-theme
plymouth-set-default-theme -R bgrt
```