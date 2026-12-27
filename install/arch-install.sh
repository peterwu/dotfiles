#!/usr/bin/env bash
#
# Automated Arch Linux installation.
#
# Run from the archiso live environment:
#
#   curl -O https://raw.githubusercontent.com/peterwu/dotfiles/master/install/arch-install.sh
#   bash arch-install.sh
#
# Everything is configured at the top of this file. The script partitions
# the disk, installs the base system, sets up networking (iwd +
# systemd-networkd), swap (zram), X with herbstluftwm and lightdm, and
# reboots into a working environment.

set -e

# --- configuration ---------------------------------------------------------

DISK=/dev/nvme0n1
HOSTNAME=mulberry
USERNAME=peter
TIMEZONE=America/Toronto
ROOT_PASSWD=root
USER_PASSWD=peter
WIFI_DEVICE=wlan0
# leave empty to keep the default mirror list
MIRRORLIST=

# --- sanity check ----------------------------------------------------------

if [ ! -f /usr/bin/pacstrap ]; then
    echo "ERROR: This script must be run from the archiso live environment."
    exit 1
fi

if [ "$(id -u)" -ne 0 ]; then
    echo "ERROR: This script must be run as root."
    exit 1
fi

# --- partition the disk ----------------------------------------------------

sfdisk $DISK <<< "
    label: gpt
    size=512M,type=U,bootable
    size=+,type=L
"

PART1_UUID=$(sfdisk -q --part-uuid $DISK 1)
PART2_UUID=$(sfdisk -q --part-uuid $DISK 2)

PART1=$(sfdisk -q -l $DISK -o Device,UUID | grep -i $PART1_UUID | cut -d' ' -f1)
PART2=$(sfdisk -q -l $DISK -o Device,UUID | grep -i $PART2_UUID | cut -d' ' -f1)

# --- create file systems ---------------------------------------------------

mkfs.fat -F32 $PART1
mkfs.btrfs -L btrfs $PART2

# --- create btrfs subvolumes -----------------------------------------------

mount $PART2 /mnt
btrfs subvolume create /mnt/@
btrfs subvolume create /mnt/@home
btrfs subvolume create /mnt/@var
btrfs subvolume create /mnt/@snapshots
umount /mnt

# --- mount everything ------------------------------------------------------

mount -o relatime,compress-force=zstd,ssd,discard=async,space_cache=v2,subvol=@ $PART2 /mnt
mkdir -p /mnt/{home,var,.snapshots,boot}
mount -o relatime,compress-force=zstd,ssd,discard=async,space_cache=v2,subvol=@home  $PART2 /mnt/home
mount -o relatime,compress-force=zstd,ssd,discard=async,space_cache=v2,subvol=@var   $PART2 /mnt/var
mount -o relatime,compress-force=zstd,ssd,discard=async,space_cache=v2,subvol=@snapshots $PART2 /mnt/.snapshots
mount $PART1 /mnt/boot

# --- select mirrors if requested -------------------------------------------

if [ -n "$MIRRORLIST" ]; then
    cp $MIRRORLIST /etc/pacman.d/mirrorlist
fi

# --- install the base system ------------------------------------------------

pacstrap -i /mnt base base-devel btrfs-progs vi efibootmgr sudo intel-ucode \
           linux linux-firmware iwd git

genfstab -U /mnt > /mnt/etc/fstab

# --- configure the new system (chroot) -------------------------------------

cat << EOF | arch-chroot /mnt /bin/bash
set -e

# time zone
ln -sf /usr/share/zoneinfo/$TIMEZONE /etc/localtime
hwclock --systohc --utc

# localization
sed -i 's/^#en_US.UTF-8 UTF-8/en_US.UTF-8 UTF-8/' /etc/locale.gen
locale-gen
echo "LANG=en_US.UTF-8" > /etc/locale.conf

# hostname and hosts
echo $HOSTNAME > /etc/hostname
cat > /etc/hosts << HOSTS
127.0.0.1   localhost
::1         localhost
127.0.1.1   $HOSTNAME.localdomain $HOSTNAME
HOSTS

# mkinitcpio: btrfs and keymap support
sed -i 's/^MODULES=()/MODULES=(i915)/' /etc/mkinitcpio.conf
sed -i 's/ fsck / btrfs keymap /' /etc/mkinitcpio.conf
sed -i 's/^#COMPRESSION="lz4"/COMPRESSION="lz4"/' /etc/mkinitcpio.conf
mkinitcpio -p linux

# root password
echo "root:$ROOT_PASSWD" | chpasswd
passwd --expire root

# user account
useradd -m -G wheel -s /bin/bash $USERNAME
echo "$USERNAME:$USER_PASSWD" | chpasswd
passwd --expire $USERNAME
sed -i 's/^# %wheel ALL=(ALL: ALL) ALL/%wheel ALL=(ALL: ALL) ALL/' /etc/sudoers

# pacman: color and verbose package lists
sed -i -e 's/^#Color/Color/' -e 's/^#VerbosePkgLists/VerbosePkgLists/' /etc/pacman.conf

# zram (and disable zswap via kernel parameter)
pacman -S --noconfirm --needed zram-generator
cat > /etc/systemd/zram-generator.conf << ZRAM
[zram0]
zram-fraction = 0.25
max-zram-size = 8192
ZRAM

# iwd: enable built-in network configuration
cat > /etc/iwd/main.conf << IWD
[General]
EnableNetworkConfiguration=true

[Scan]
DisablePeriodicScan=true
IWD

# systemd-network: wired and wireless
cat > /etc/systemd/network/20-wired.network << WIRED
[Match]
Name=enp1s0

[Network]
DHCP=yes
WIRED

cat > /etc/systemd/network/25-wireless.network << WIRELESS
[Match]
Name=wlan0

[Network]
DHCP=yes

[DHCP]
RouteMetric=20
WIRELESS

# enable services
systemctl enable systemd-networkd.service
systemctl enable systemd-resolved.service
systemctl enable iwd.service

# lightdm with gtk greeter
cat > /etc/lightdm/lightdm.conf << LIGHTDM
[Seat:*]
greeter-session=lightdm-gtk-greeter
LIGHTDM

cat > /etc/lightdm/lightdm-gtk-greeter.conf << GREETER
[greeter]
theme-name = Default
icon-theme-name = Adwaita
font-name = Cantarell 11
xft-antialias = true
xft-dpi = 120
xft-hintstyle = hintful
xft-rgba = rgb
indicators = ~session;~spacer;~clock;~spacer;~power
clock-format = %a %H:%M %Z
at-spi-enabled = false
GREETER

# suspend after 2 minutes of inactivity, lock before suspend
cat > /etc/systemd/system/light-locker@.service << LOCK
[Unit]
Description=Lock X session using light-locker for user %i
Before=sleep.target

[Service]
User=%i
Environment=DISPLAY=:0
ExecStartPre=/usr/bin/xset dpms force suspend
ExecStart=/usr/bin/light-locker-command --lock

[Install]
WantedBy=sleep.target
LOCK
sed -i -e 's/^#IdleAction=.*/IdleAction=suspend/' \
       -e 's/^#IdleActionSec=.*/IdleActionSec=2min/' /etc/systemd/logind.conf

# disable usb wakeup
mkdir -p /etc/tmpfiles.d
cat > /etc/tmpfiles.d/disable-usb-wakeup.conf << WAKEUP
#    Path                  Mode UID  GID  Age Argument
w    /proc/acpi/wakeup     -    -    -    -   XHC
WAKEUP

# systemd-boot
bootctl --path=/boot install
cat > /boot/loader/loader.conf << LOADER
default      arch
timeout      3
editor       0
console-mode max
LOADER

ROOT_UUID=\$(blkid $PART2 -s UUID -o value)
mkdir -p /boot/loader/entries
cat > /boot/loader/entries/arch.conf << ENTRY
title    Arch Linux
linux    /vmlinuz-linux
initrd   /intel-ucode.img
initrd   /initramfs-linux.img
options  root=UUID=$ROOT_UUID rootflags=subvol=@ rw zswap.enabled=0 fbcon=font:TER16x32
ENTRY

# graphical target on boot
systemctl set-default graphical.target

# done
exit
EOF

# --- install the desktop environment (chroot) ------------------------------

cat << EOF | arch-chroot /mnt /bin/bash
set -e

# xorg and window manager
pacman -S --noconfirm --needed \
    xorg-server xorg-apps \
    herbstluftwm \
    alacritty picom rofi scrot \
    lightdm lightdm-gtk-greeter light-locker

# editors, applications, input methods
pacman -S --noconfirm --needed \
    neovim emacs \
    firefox libreoffice stow feh \
    ibus ibus-libpinyin

# fonts
pacman -S --noconfirm --needed \
    noto-fonts noto-fonts-cjk noto-fonts-emoji noto-fonts-extra \
    ttf-symbola

# feh as default image viewer
for type in gif jpeg png webp; do
    xdg-mime default feh.desktop image/$type
done

# done
exit
EOF

# --- per-user setup ---------------------------------------------------------

BUILD_DIR=$(mktemp -d)
trap 'rm -rf $BUILD_DIR' EXIT

# build AUR packages as the user (makepkg refuses to run as root)
for pkg in yay lemonbar-xft-git; do
    sudo -u $USERNAME bash -c "
        set -e
        git clone https://aur.archlinux.org/$pkg.git $BUILD_DIR/$pkg
        cd $BUILD_DIR/$pkg
        makepkg -sfic --noconfirm
    "
    pacman -U --noconfirm $BUILD_DIR/$pkg/$pkg-*.pkg.tar.*
done

# Bibata cursor theme
sudo -u $USERNAME bash -c "
    set -e
    mkdir -p ~/.local/share/icons
    curl -L -o $BUILD_DIR/bibata.tar.xz \\
        https://github.com/ful1e5/Bibata_Cursor/releases/latest/download/Bibata-Modern-Classic.tar.xz
    tar xJf $BUILD_DIR/bibata.tar.xz -C ~/.local/share/icons
"

# Xresources
sudo -u $USERNAME tee /home/$USERNAME/.Xresources > /dev/null << 'XRES'
! General
Xft.dpi       : 120
Xft.autohint  : true
Xft.lcdfilter : lcddefault
Xft.hintstyle : hintfull
Xft.hinting   : true
Xft.antialias : true
Xft.rgba      : rgb

! Cursor
Xcursor.theme:  Bibata-Modern-Classic
XRES

# --- finish ------------------------------------------------------------------

umount -R /mnt

echo ""
echo "Installation is now complete!"
echo "Type $(tput setaf 2)reboot$(tput sgr0) to restart the machine."
echo ""
echo "After rebooting, connect to wifi with:"
echo "  iwctl station $WIFI_DEVICE connect <SSID>"
