# My Ubuntu Setup

Fully automated installation: boot an Ubuntu environment, download the
install script, run it, reboot into a working environment.

## Preparation

### Download the desktop iso

https://ubuntu.com/download/desktop

### Create bootable USB key

```bash
dd bs=4M if=/path/to/ubuntu-XYZ-desktop-amd64.iso of=/dev/sdx status=progress && sync
```

### Boot into a shell with network access

The script bootstraps the system with debootstrap, so it runs from any
working Ubuntu environment. Options:

- Boot the desktop iso and choose **Try Ubuntu**, then open a terminal
  and connect to wifi with `iwctl`.
- An existing Ubuntu installation.

Then switch to a root shell:

```bash
sudo -i
```

## Installation

Download and run the install script. Edit the variables at the top of
the script first if needed (suite, disk, hostname, user, timezone,
passwords, interfaces, wifi firmware):

```bash
curl -O https://raw.githubusercontent.com/peterwu/dotfiles/master/install/ubuntu-install.sh
vi ubuntu-install.sh   # optional: adjust configuration
bash ubuntu-install.sh
```

The script performs, non-interactively:

1. **Partitioning** — GPT with a 512M EFI boot partition and BTRFS for
   the rest
2. **File systems** — FAT32 `/boot/efi`, BTRFS root with `@`, `@home`
   and `@var` subvolumes (zstd, noatime, discard)
3. **Bootstrap** — debootstrap, apt sources, kernel + firmware,
   systemd-boot
4. **User** — account in `sudo`; doas configured to permit the `sudo`
   group; root password set with forced change at first login
5. **Networking** — ifupdown removed; iwd with built-in network
   configuration, systemd-networkd (wired + wireless),
   systemd-resolved; iwlwifi firmware copied from the host
6. **Swap** — zram-generator
7. **Desktop** — Xorg, herbstluftwm, alacritty, picom, dunst, feh,
   scrot, lightdm with gtk greeter, PipeWire audio, graphical target
   on boot
8. **Software** — neovim, emacs, firefox, ibus with libpinyin, noto
   fonts, symbola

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