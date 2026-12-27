#!/usr/bin/env bash
#
# Automated Fedora installation.
#
# Run from the Fedora Everything live environment:
#
#   curl -O https://raw.githubusercontent.com/peterwu/dotfiles/master/install/fedora-install.sh
#   bash fedora-install.sh
#
# Everything is configured at the top of this file. The script partitions
# the disk, bootstraps a minimal system, sets up systemd-boot, iwd +
# systemd-networkd networking, and a herbstluftwm X desktop, then
# reboots into a working environment.

set -e

# --- configuration ---------------------------------------------------------

DISK=/dev/vda
HOSTNAME=mulberry
USERNAME=peter
ROOT_PASSWD=root
USER_PASSWD=peter
TIMEZONE=America/Toronto
WIRED_INTERFACE=enp0s31f6
WIFI_INTERFACE=wlp4s0
IWLWIFI_FIRMWARE=iwlwifi-8265-36.ucode.xz
# IWLWIFI_FIRMWARE=iwlwifi-QuZ-a0-hr-b0-72.ucode.xz

# --- sanity check ----------------------------------------------------------

if ! command -v dnf > /dev/null; then
    echo "ERROR: This script must be run from the Fedora Everything live environment."
    exit 1
fi

if [ "$(id -u)" -ne 0 ]; then
    echo "ERROR: This script must be run as root."
    exit 1
fi

# disable selinux
setenforce 0

# --- partition the disk ----------------------------------------------------

sfdisk $DISK <<< "
    label: gpt
    size=512M,type=U,bootable
    size=+,type=L
"

# partition ids (actually PARTUUID)
PART1_UUID=$(sfdisk -q --part-uuid $DISK 1)
PART2_UUID=$(sfdisk -q --part-uuid $DISK 2)

PART1=$(sfdisk -q -l $DISK -o Device,UUID | grep -i $PART1_UUID | cut -d' ' -f1)
PART2=$(sfdisk -q -l $DISK -o Device,UUID | grep -i $PART2_UUID | cut -d' ' -f1)

# --- create file systems ---------------------------------------------------

mkfs.fat -F32 $PART1
mkfs.btrfs -f $PART2

# --- create btrfs subvolumes -----------------------------------------------

mount $PART2 /mnt
btrfs subvolume create /mnt/@
btrfs subvolume create /mnt/@home
btrfs subvolume create /mnt/@var
umount /mnt

# --- mount everything ------------------------------------------------------

mount -o compress=zstd:1,subvol=@ $PART2 /mnt
mkdir -p /mnt/{home,var,boot/efi}
mount -o compress=zstd:1,subvol=@home $PART2 /mnt/home
mount -o compress=zstd:1,subvol=@var  $PART2 /mnt/var
mount $PART1 /mnt/boot/efi

# --- bootstrap the minimal system ------------------------------------------

mkdir -p /mnt/{proc,sys,dev/pts}
mount -t proc proc /mnt/proc
mount -t sysfs sys /mnt/sys
mount -B /dev /mnt/dev
mount -t devpts pts /mnt/dev/pts

echo "install_weak_deps=False" >> /etc/dnf/dnf.conf
source /etc/os-release
dnf -y --installroot=/mnt --releasever=$VERSION_ID install @minimal-environment
dnf -y --installroot=/mnt install glibc-langpack-en

# save the iwlwifi firmware on the host
mkdir -p /mnt/usr/lib/firmware
cp /lib/firmware/$IWLWIFI_FIRMWARE /mnt/usr/lib/firmware/

# use the host's resolv.conf
mv /mnt/etc/resolv.conf{,.orig}
cp -L /etc/resolv.conf /mnt/etc

# --- generate /etc/fstab ---------------------------------------------------

PART1_UUID=$(blkid $PART1 -s UUID -o value)
PART2_UUID=$(blkid $PART2 -s UUID -o value)
PART1_UUID=$(printf "%-${#PART2_UUID}s" $PART1_UUID)
cat > /mnt/etc/fstab << EOF
UUID=$PART1_UUID /boot/efi vfat  umask=0077                       0 2
UUID=$PART2_UUID /         btrfs compress=zstd:1,subvol=@         0 0
UUID=$PART2_UUID /home     btrfs compress=zstd:1,subvol=@home     0 0
UUID=$PART2_UUID /var      btrfs compress=zstd:1,subvol=@var      0 0
EOF

# --- configure the base system (chroot) ------------------------------------

cat << EOF | chroot /mnt /bin/bash
set -e

mount -a
mount -t efivarfs efivarfs /sys/firmware/efi/efivars

# relabel upon reboot
fixfiles -F onboot

# remove grub2
rm -rf /etc/dnf/protected.d/{grub*,shim}.conf
dnf remove -y grubby grub2* shim* memtest86
rm -rf /boot/{grub2,loader}

# remove unused programs
rm -rf /etc/dnf/protected.d/sudo.conf
dnf remove -y nano sssd* sudo vim-minimal yum

# remove NetworkManager
dnf remove -y NetworkManager dhcp-client

# install essential programs
echo "install_weak_deps=False" >> /etc/dnf/dnf.conf
dnf install -y btrfs-progs       \
               doas              \
               efibootmgr        \
               iwd               \
               systemd-boot      \
               systemd-networkd  \
               vim

bootctl install --efi-boot-option-description="Fedora"
dnf install -y kernel

systemd-firstboot               \
    --locale="en_US.UTF-8"      \
    --keymap="us"               \
    --timezone="$TIMEZONE"      \
    --hostname="$HOSTNAME"

echo "root:$ROOT_PASSWD" | chpasswd
passwd --expire root

# user account (doas permits the wheel group by default)
useradd -m -G wheel -s /bin/bash $USERNAME
echo "$USERNAME:$USER_PASSWD" | chpasswd
passwd --expire $USERNAME

# done
exit
EOF

# --- install the desktop environment (chroot) ------------------------------

cat << EOF | chroot /mnt /bin/bash
set -e

# xorg and window manager
dnf install -y xorg-x11-server-Xorg \
                xorg-x11-xinit      \
                xorg-x11-drv-libinput \
                mesa-*-drivers      \
                herbstluftwm

# window manager utils and screen locker
dnf install -y feh picom dunst xset \
                xss-lock xsecurelock

# audio
dnf install -y wireplumber pipewire pipewire-utils \
                pipewire-pulseaudio pulseaudio-utils

# terminal emulator
dnf install -y kitty

# editors, browsers, input methods
dnf install -y vim emacs firefox \
                ibus ibus-libpinyin \
                dbus-daemon

# fonts
dnf install -y google-noto-sans-fonts google-noto-serif-fonts \
                google-noto-sans-mono-fonts google-noto-emoji-fonts

# done
exit
EOF

# --- configure networking (iwd + systemd-networkd) -------------------------

mkdir -p /mnt/etc/iwd /mnt/etc/systemd/network
cat > /mnt/etc/iwd/main.conf << IWD
[General]
EnableNetworkConfiguration=true

[Scan]
DisablePeriodicScan=true
IWD

cat > /mnt/etc/systemd/network/20-wired.network << WIRED
[Match]
Name=$WIRED_INTERFACE

[Network]
DHCP=yes

[DHCPv4]
RouteMetric=10
WIRED

cat > /mnt/etc/systemd/network/25-wireless.network << WIRELESS
[Match]
Name=$WIFI_INTERFACE

[Network]
DHCP=yes

[DHCPv4]
RouteMetric=20
WIRELESS

# --- power, udev and misc settings ------------------------------------------

mkdir -p /mnt/etc/tmpfiles.d /mnt/etc/udev/rules.d \
         /mnt/etc/systemd/system /mnt/usr/local/bin

# suspend after idle
cat > /mnt/etc/systemd/logind.conf << LOGIND
[Login]
IdleAction=suspend
IdleActionSec=2min
LOGIND

# disable usb wakeup
cat > /mnt/etc/tmpfiles.d/disable-usb-wakeup.conf << WAKEUP
#    Path                  Mode UID  GID  Age Argument
w    /proc/acpi/wakeup     -    -    -    -   XHC
WAKEUP

# backlight udev rule
cat > /mnt/etc/udev/rules.d/90-backlight.rules << 'UDEV'
SUBSYSTEM=="backlight", ACTION=="add",
RUN+="/bin/chgrp video /sys/class/backlight/intel_backlight/brightness",
RUN+="/bin/chmod g+w   /sys/class/backlight/intel_backlight/brightness"
UDEV

# numlock on startup
cat > /mnt/usr/local/bin/numlock << 'NUMLOCK'
#!/usr/bin/env bash

for tty in /dev/tty{1..6}
do
    /usr/bin/setleds -D +num < "$tty";
done
NUMLOCK
chmod +x /mnt/usr/local/bin/numlock

cat > /mnt/etc/systemd/system/numlock.service << 'NUMSVC'
[Unit]
Description=numlock

[Service]
ExecStart=/usr/local/bin/numlock
StandardInput=tty
RemainAfterExit=yes

[Install]
WantedBy=multi-user.target
NUMSVC

# welcome prompt before startx
cat > /mnt/usr/local/bin/welcome << 'WELCOME'
#!/usr/bin/env bash

host_name=$(hostname)
real_name=$(getent passwd `whoami`|cut -d: -f5)

export LESSHISTFILE=-
export XAUTHORITY=$XDG_RUNTIME_DIR/.Xauthority

echo "Hi ${real_name}, welcome to ${host_name}!" | /usr/bin/cowsay

echo ""
read -e -p "Would you like to $(tput setaf 2)startx$(tput sgr0)? (Y/n) " answer
answer=${answer:=Y}

if [[ ${answer^} == "Y" ]]; then
    exec /usr/local/bin/startx
else
    exec /bin/bash
fi
WELCOME
chmod +x /mnt/usr/local/bin/welcome

cat > /mnt/usr/local/bin/startx << 'STARTX'
#!/usr/bin/env bash

# When starting the defaultserver start X on the current tty to avoid
# the startx session being seen as inactive:
# "https://bugzilla.redhat.com/show_bug.cgi?id=806491"
tty=$(tty)
if expr "$tty" : '/dev/tty[0-9][0-9]*$' > /dev/null; then
        tty_num=$(echo "$tty" | grep -oE '[0-9]+$')
        vtarg="vt$tty_num -keeptty"

        exec xinit $HOME/.config/X11/xinitrc -- /usr/bin/X $DISPLAY $vtarg -auth $XAUTHORITY &> /dev/null
fi
STARTX
chmod +x /mnt/usr/local/bin/startx

# --- enable services (chroot) -----------------------------------------------

cat << EOF | chroot /mnt /bin/bash
set -e

systemctl enable iwd
systemctl enable systemd-networkd
systemctl enable systemd-resolved
systemctl enable numlock.service
systemctl disable raid-check.timer
systemctl set-default graphical.target

# done
exit
EOF

# --- finish ------------------------------------------------------------------

umount -n -R /mnt

echo ""
echo "Installation is now complete!"
echo "Type $(tput setaf 2)reboot$(tput sgr0) to restart the machine."
echo ""
echo "After rebooting, connect to wifi with:"
echo "  iwctl station $WIFI_INTERFACE connect <SSID>"
