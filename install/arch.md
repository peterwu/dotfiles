# My Arch Linux Setup

Fully automated installation: boot the archiso, download the install
script, run it, reboot into a working environment.

## Preparation

### Create bootable USB key

```bash
dd bs=4M if=/path/to/archlinux.iso of=/dev/sdx status=progress && sync
```

### Remove old boot entries in UEFI menu

```bash
efibootmgr -b <boot-number> -B
```

### Boot the USB key

Connect to wifi if needed:

```bash
iwctl station wlp3s0 connect [SSID]
```

## Installation

Download and run the install script. Edit the variables at the top of
the script first if needed (disk, hostname, user, timezone, passwords,
wifi device, mirror list):

```bash
curl -O https://raw.githubusercontent.com/peterwu/dotfiles/master/install/arch-install.sh
vi arch-install.sh   # optional: adjust configuration
bash arch-install.sh
```

The script performs, non-interactively:

1. **Partitioning** — GPT with a 512M EFI boot partition and BTRFS for
   the rest
2. **File systems** — FAT32 boot, BTRFS root with `@`, `@home`,
   `@var`, `@snapshots` subvolumes (zstd compression)
3. **Base system** — pacstrap, locale, timezone, hostname, mkinitcpio
   (btrfs/keymap hooks, lz4), systemd-boot
4. **User** — account in `wheel` with sudo enabled
5. **Networking** — iwd with built-in network configuration,
   systemd-networkd (wired + wireless), systemd-resolved
6. **Swap** — zram-generator (zswap disabled via kernel parameter)
7. **Desktop** — Xorg, herbstluftwm, alacritty, picom, rofi, scrot,
   lightdm with gtk greeter, lock-before-suspend
8. **Software** — neovim, emacs, firefox, libreoffice, feh, ibus with
   libpinyin, noto fonts, yay and lemonbar built from AUR, Bibata
   cursor theme, `~/.Xresources`

## Reboot

```bash
reboot
```

After rebooting, log in as the configured user and connect to wifi:

```bash
systemctl enable --now iwd.service
iwctl station wlan0 connect [SSID]
```