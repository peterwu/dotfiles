# My Debian Setup

Fully automated installation: boot a Debian environment, download the
install script, run it, reboot into a working environment.

## Preparation

### Download the netinst iso

https://www.debian.org/devel/debian-installer/

### Create bootable USB key

```bash
dd bs=4M if=/path/to/debian-XYZ-netinst-amd64.iso of=/dev/sdx status=progress && sync
```

### Boot into a shell with network access

The script bootstraps the system with debootstrap, so it runs from any
working Debian environment. Options:

- **Expert Install** from the netinst iso — press Ctrl+Alt+F2 during
  the installation to drop to a root shell, then connect to wifi with
  `iwctl`.
- A Debian rescue/live image with network access.

## Installation

Download and run the install script. Edit the variables at the top of
the script first if needed (suite, disk, hostname, user, timezone,
passwords, interfaces):

```bash
curl -O https://raw.githubusercontent.com/peterwu/dotfiles/master/install/debian-install.sh
vi debian-install.sh   # optional: adjust configuration
bash debian-install.sh
```

The script performs, non-interactively:

1. **Partitioning** — GPT with a 512M EFI boot partition and BTRFS for
   the rest
2. **File systems** — FAT32 `/boot/efi`, BTRFS root with `@` and
   `@home` subvolumes (zstd, noatime, discard)
3. **Bootstrap** — debootstrap, apt sources, kernel + firmware, grub
   with EFI and secure boot
4. **User** — account in `sudo` with sudo enabled, root password set
   with forced change at first login
5. **Networking** — ifupdown removed; iwd with built-in network
   configuration, systemd-networkd (wired + wireless),
   systemd-resolved
6. **Swap** — zram-generator
7. **Security** — apparmor enabled via kernel parameters, auditd
8. **Desktop** — Xorg, herbstluftwm, alacritty, picom, dunst, feh,
   scrot, lightdm with gtk greeter, PipeWire audio, graphical target
   on boot
9. **Software** — neovim, emacs, firefox-esr, ibus with libpinyin,
   noto fonts, symbola

## Reboot

```bash
reboot
```

After rebooting, log in as the configured user and connect to wifi:

```bash
systemctl enable --now iwd.service
iwctl station wlan0 connect [SSID]
```

## Post-install

Manual steps not covered by the script.

### Dotfiles

The script installs packages only. After setting up the dotfiles,
create a `~/.xsession` for lightdm so herbstluftwm appears as a
session choice:

```bash
exec herbstluftwm
```