#!/usr/bin/env bash
#
# Automated Ubuntu installation.
#
# Run from an Ubuntu environment with network access (e.g. the live
# session's shell, or an existing Ubuntu host):
#
#   curl -O https://raw.githubusercontent.com/peterwu/dotfiles/master/install/ubuntu-install.sh
#   bash ubuntu-install.sh
#
# Everything is configured at the top of this file. The script
# partitions the disk, bootstraps a minimal system with debootstrap,
# sets up systemd-boot, networking (iwd + systemd-networkd), swap
# (zram), X with herbstluftwm and lightdm, and reboots into a working
# environment.

set -e

# --- configuration ---------------------------------------------------------

SUITE=noble
DISK=/dev/vda
HOSTNAME=mulberry
USERNAME=peter
ROOT_PASSWD=root
USER_PASSWD=peter
TIMEZONE=America/Toronto
WIRED_INTERFACE=enp1s0
WIFI_INTERFACE=wlan0
IWLWIFI_FIRMWARE=iwlwifi-8265-36.ucode
# IWLWIFI_FIRMWARE=iwlwifi-QuZ-a0-hr-b0-72.ucode

# --- sanity check ----------------------------------------------------------

if [ "$(id -u)" -ne 0 ]; then
    echo "ERROR: This script must be run as root."
    exit 1
fi

apt update
apt install --yes debootstrap arch-install-scripts

# --- partition the disk ----------------------------------------------------

sfdisk $DISK <<< "
    label: gpt
    size=512M,type=U,bootable
    size=+,type=L
"

partprobe $DISK
sleep 2

PART1=${DISK}1
PART2=${DISK}2

# --- create file systems ---------------------------------------------------

mkfs.vfat -F32 $PART1
mkfs.btrfs -f $PART2

# --- create btrfs subvolumes -----------------------------------------------

mount $PART2 /mnt
btrfs subvolume create /mnt/@
btrfs subvolume create /mnt/@home
btrfs subvolume create /mnt/@var
umount /mnt

# --- mount everything ------------------------------------------------------

MOUNT_OPTS=rw,noatime,space_cache=v2,compress=zstd,ssd,discard=async
mount -o $MOUNT_OPTS,subvol=@ $PART2 /mnt
mkdir -p /mnt/{home,var,boot/efi}
mount -o $MOUNT_OPTS,subvol=@home $PART2 /mnt/home
mount -o $MOUNT_OPTS,subvol=@var $PART2 /mnt/var
mount $PART1 /mnt/boot/efi

# --- bootstrap the minimal system ------------------------------------------

debootstrap $SUITE /mnt

for dir in dev proc sys; do
    mount --rbind /$dir /mnt/$dir
    mount --make-rslave /mnt/$dir
done

genfstab -U /mnt >> /mnt/etc/fstab

# save the iwlwifi firmware from the host (needed before the kernel is
# installed, for wifi during the install)
mkdir -p /mnt/lib/firmware
cp /lib/firmware/$IWLWIFI_FIRMWARE /mnt/lib/firmware/

# keymaps missing from the debootstrap keymap package
# https://bugs.debian.org/cgi-bin/bugreport.cgi?bug=790955
wget https://mirrors.edge.kernel.org/pub/linux/utils/kbd/kbd-2.7.1.tar.gz -O /tmp/kbd-2.7.1.tar.gz
tar xzf /tmp/kbd-2.7.1.tar.gz -C /tmp
mkdir -p /mnt/usr/share/keymaps
cp -Rp /tmp/kbd-2.7.1/data/keymaps/* /mnt/usr/share/keymaps/

# --- configure the new system (chroot) -------------------------------------

cat << EOF | chroot /mnt /bin/bash
set -e

mount -t efivarfs efivarfs /sys/firmware/efi/efivars

# apt sources
cat > /etc/apt/sources.list << SOURCES
deb http://archive.ubuntu.com/ubuntu/ $SUITE           main restricted universe multiverse
deb http://archive.ubuntu.com/ubuntu/ $SUITE-updates   main restricted universe multiverse
deb http://archive.ubuntu.com/ubuntu/ $SUITE-backports main restricted universe multiverse
deb http://archive.ubuntu.com/ubuntu/ $SUITE-security  main restricted universe multiverse
SOURCES

# don't install recommends
cat > /etc/apt/apt.conf.d/99norecommends << NOREC
APT::Install-Recommends "false";
NOREC

apt update
apt dist-upgrade --yes

# kernel, firmware, zstd, doas
apt install --yes linux-generic linux-firmware zstd doas

# systemd-boot
PART2_UUID=\$(blkid $PART2 -s UUID -o value)
bootctl install --efi-boot-option-description="Ubuntu"

mkdir -p /boot/efi/ubuntu
cp /boot/vmlinuz /boot/efi/ubuntu
cp /boot/initrd.img /boot/efi/ubuntu

cat > /boot/efi/loader/loader.conf << LOADER
timeout 0
editor  0
LOADER

cat > /boot/efi/loader/entries/ubuntu.conf << ENTRY
title      Ubuntu
options    root=UUID=$PART2_UUID ro rootflags=subvol=@ rhgb quiet splash
linux      /ubuntu/vmlinuz
initrd     /ubuntu/initrd.img
ENTRY

# localization
locale-gen --purge en_US.UTF-8
echo "LANG=en_US.UTF-8" > /etc/locale.conf

# timezone, hostname, keymap
ln -sf /usr/share/zoneinfo/$TIMEZONE /etc/localtime
echo $HOSTNAME > /etc/hostname
echo "KEYMAP=us" > /etc/vconsole.conf

# root password
echo "root:$ROOT_PASSWD" | chpasswd
passwd --expire root

# user account
useradd -m -G sudo -s /bin/bash $USERNAME
echo "$USERNAME:$USER_PASSWD" | chpasswd
passwd --expire $USERNAME

# doas: permit the sudo group
cat > /etc/doas.conf << DOAS
permit persist :sudo
DOAS
chmod 400 /etc/doas.conf

# networking: replace ifupdown with iwd + systemd-networkd
apt install --yes iwd systemd-networkd systemd-resolved
rm -rf /etc/network
apt purge --yes ifupdown

mkdir -p /etc/systemd/network
cat > /etc/systemd/network/20-wired.network << WIRED
[Match]
Name=$WIRED_INTERFACE

[Network]
DHCP=yes
WIRED

cat > /etc/systemd/network/25-wireless.network << WIRELESS
[Match]
Name=$WIFI_INTERFACE

[Network]
DHCP=yes
WIRELESS

mkdir -p /etc/iwd
cat > /etc/iwd/main.conf << IWD
[General]
EnableNetworkConfiguration=true

[Scan]
DisablePeriodicScan=true
IWD

systemctl enable systemd-networkd
systemctl enable systemd-resolved
systemctl enable iwd

# zram swap
apt install --yes systemd-zram-generator
cat > /etc/systemd/zram-generator.conf << ZRAM
[zram0]
zram-fraction = 0.25
max-zram-size = 8192
ZRAM

# remove unwanted apps
apt purge --yes nano

# done
exit
EOF

# --- install the desktop environment (chroot) ------------------------------

cat << EOF | chroot /mnt /bin/bash
set -e

# xorg and window manager
apt install --yes xorg xinit xserver-xorg-input-libinput \
                  herbstluftwm

# window manager utils and screen locker
apt install --yes alacritty picom dunst feh scrot x11-xserver-utils \
                  lightdm lightdm-gtk-greeter light-locker

# audio
apt install --yes pipewire pipewire-audio pipewire-pulse \
                  wireplumber pipewire-utils pulseaudio-utils

# editors, applications, input methods
apt install --yes neovim emacs firefox \
                  ibus ibus-libpinyin \
                  dbus-daemon

# fonts
apt install --yes fonts-noto fonts-noto-cjk fonts-noto-color-emoji \
                  fonts-symbola

# lightdm with gtk greeter
cat > /etc/lightdm/lightdm.conf << LIGHTDM
[Seat:*]
greeter-session=lightdm-gtk-greeter
LIGHTDM

# enable services
systemctl enable lightdm
systemctl set-default graphical.target

# done
exit
EOF

# --- finish ------------------------------------------------------------------

umount -R /mnt

echo ""
echo "Installation is now complete!"
echo "Type $(tput setaf 2)reboot$(tput sgr0) to restart the machine."
echo ""
echo "After rebooting, connect to wifi with:"
echo "  iwctl station $WIFI_INTERFACE connect <SSID>"