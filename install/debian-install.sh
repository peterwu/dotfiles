#!/usr/bin/env bash
#
# Automated Debian installation.
#
# Run from a Debian environment with network access (e.g. the shell of
# the Expert Install, or a rescue image):
#
#   curl -O https://raw.githubusercontent.com/peterwu/dotfiles/master/install/debian-install.sh
#   bash debian-install.sh
#
# Everything is configured at the top of this file. The script
# partitions the disk, bootstraps a minimal system with debootstrap,
# sets up grub, networking (iwd + systemd-networkd), swap (zram), X
# with herbstluftwm and lightdm, and reboots into a working
# environment.

set -e

# --- configuration ---------------------------------------------------------

SUITE=trixie
DISK=/dev/sda
HOSTNAME=mulberry
USERNAME=peter
ROOT_PASSWD=root
USER_PASSWD=peter
TIMEZONE=America/Toronto
WIRED_INTERFACE=enp1s0
WIFI_INTERFACE=wlan0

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
umount /mnt

# --- mount everything ------------------------------------------------------

MOUNT_OPTS=rw,noatime,space_cache=v2,compress=zstd,ssd,discard=async
mount -o $MOUNT_OPTS,subvol=@ $PART2 /mnt
mkdir -p /mnt/{home,boot/efi}
mount -o $MOUNT_OPTS,subvol=@home $PART2 /mnt/home
mount $PART1 /mnt/boot/efi

# --- bootstrap the minimal system ------------------------------------------

debootstrap $SUITE /mnt

for dir in dev proc sys; do
    mount --rbind /$dir /mnt/$dir
    mount --make-rslave /mnt/$dir
done

genfstab -U /mnt >> /mnt/etc/fstab

# keymaps missing from the debootstrap keymap package
# https://bugs.debian.org/cgi-bin/bugreport.cgi?bug=790955
wget https://mirrors.kernel.org/pub/linux/utils/kbd/kbd-2.7.1.tar.gz -O /tmp/kbd-2.7.1.tar.gz
tar xzf /tmp/kbd-2.7.1.tar.gz -C /tmp
mkdir -p /mnt/usr/share/keymaps
cp -Rp /tmp/kbd-2.7.1/data/keymaps/* /mnt/usr/share/keymaps/

# --- configure the new system (chroot) -------------------------------------

cat << EOF | chroot /mnt /bin/bash
set -e

# apt sources
cat > /etc/apt/sources.list << SOURCES
deb http://deb.debian.org/debian               $SUITE           main contrib non-free non-free-firmware
deb http://deb.debian.org/debian               $SUITE-updates   main contrib non-free non-free-firmware
deb http://deb.debian.org/debian               $SUITE-backports main contrib non-free non-free-firmware
deb http://security.debian.org/debian-security $SUITE-security  main contrib non-free non-free-firmware
SOURCES

# don't install recommends
cat > /etc/apt/apt.conf.d/99norecommends << NOREC
APT::Install-Recommends "false";
NOREC

apt update
apt dist-upgrade --yes

# kernel, firmware, grub
apt install --yes linux-image-amd64 firmware-linux zstd \
                  grub-efi-amd64-signed shim-signed
grub-install --efi-directory=/boot/efi --bootloader-id="Debian" --uefi-secure-boot $DISK
update-grub

# localization
apt install --yes locales
echo "en_US.UTF-8 UTF-8" >> /etc/locale.gen
locale-gen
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
sed -i 's/^# %wheel ALL=(ALL: ALL) ALL/%wheel ALL=(ALL: ALL) ALL/' /etc/sudoers
sed -i 's/^# %sudo ALL=(ALL: ALL) ALL/%sudo ALL=(ALL: ALL) ALL/' /etc/sudoers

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

# apparmor
apt install --yes apparmor apparmor-utils auditd
cat > /etc/default/grub.d/apparmor.cfg << APPARMOR
GRUB_CMDLINE_LINUX_DEFAULT="\$GRUB_CMDLINE_LINUX_DEFAULT apparmor=1 security=apparmor"
APPARMOR
update-grub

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
apt install --yes neovim emacs firefox-esr \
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