# NAS Installation Guide

## Preparation
1. download the Red Hat Enterprise Linux 10.0 Boot ISO
2. burn the iso to usb key
```bash
sudo dd bs=4M if=/path/to/rhel-10.0-x86_64-boot.iso of=/dev/sdx status=progress && sync
```
## System Installation
1. name the system **nasberry**
2. partition the ssd as follows

| Size     | Mount Point | Type            |
|----------|-------------|-----------------|
| 200M     | /boot/efi   | EFI File System |
| NVME SSD | /           | xfs             |
| SATA SSD | /data       | xfs             |

3. create an administrative account: **peter**
4. create a service account: **bee**
```bash
sudo useradd -r -s /sbin/nologin bee
```
5. do not install weak dependencies
```bash
echo "install_weak_deps=False" | sudo tee --append /etc/dnf/dnf.conf
```
6. use static IP
```bash
sudo nmcli con modify enp1s0 ipv4.method manual
sudo nmcli con modify enp1s0 ipv4.addresses 192.168.0.254/24
sudo nmcli con modify enp1s0 ipv4.gateway 192.168.0.1
sudo nmcli con modify enp1s0 ipv4.dns 192.168.0.1

sudo nmcli connection down enp1s0
sudo nmcli connection up   enp1s0
```

## Configure SELinux
1. preparation
```bash
echo "%wheel    ALL=(ALL)   ROLE=sysadm_r   NOPASSWD:ALL" |  \
sudo EDITOR="tee --append" visudo -f /etc/sudoers.d/administrators

sudo dnf install policycoreutils-python-utils \
                 policycoreutils-restorecond  \
                 selinux-policy-devel         \
                 setroubleshoot-server        \
                 setools-console

# allow ssh logins as sysadm_r:sysadm_t
sudo setsebool -P ssh_sysadm_login on

# allow HTTPD scripts and modules to connect to the network using TCP
sudo setsebool -P httpd_can_network_connect on

# https://tinyurl.com/2ay788my
# https://access.redhat.com/articles/3263671
sudo semanage login -m -s user_u -r s0 __default__

# confine peter to sysadm_u
sudo usermod -Z sysadm_u peter
sudo restorecon -RFv /home/peter
```
2. create a custom policy
```bash
# create a directory to host the files
mkdir -p ~/semodules/nasberry

# enter the directory
cd ~/semodules/nasberry

# create type enforcement file
cat << EOF > nasberry.te
policy_module(nasberry, 1.0)

# types
require {
    type container_runtime_t;
    type kvm_device_t;
    type samba_share_t;
    type semanage_store_t;
    type sysadm_sudo_t;
    type sysadm_t;
}

# classes
require {
    class chr_file { open read };
    class dir search;
    class process getpgid;
    class unix_stream_socket { bind create getattr ioctl listen setopt };
}

# allowances
allow sysadm_sudo_t semanage_store_t:dir search;

allow sysadm_sudo_t sysadm_t:process getpgid;
allow sysadm_sudo_t sysadm_t:unix_stream_socket { getattr ioctl };

allow sysadm_t container_runtime_t:unix_stream_socket { create bind listen setopt };
allow sysadm_t kvm_device_t:chr_file {open read };
EOF

# create a file context file
cat << EOF > nasberry.fc
/data/share(/.*)?  gen_context(system_u:object_r:samba_share_t,s0)

/srv/nginx-proxy/ssl/cert/nasberry.crt gen_context(system_u:object_r:cert_t,s0)
/srv/nginx-proxy/ssl/key/nasberry.key  gen_context(system_u:object_r:cert_t,s0)
EOF

# build the policy
sudo make -f /usr/share/selinux/devel/Makefile nasberry.pp

# remove the policy if already loaded
sudo semodule -r nasberry

# install the policy
sudo semodule -i nasberry.pp
```

## Configure Virtualization
1. install **libvirtd** service
```bash
sudo dnf install libvirt
sudo systemctl enable libvirtd.socket
sudo reboot
```

## Install cockpit
```bash
sudo dnf install cockpit{,-{files,machines,podman,storaged}}
sudo dnf install tuned

# remove cockpit service
sudo firewall-cmd --permanent --remove-service cockpit

# enable VNC access
sudo firewall-cmd --permanent --add-port 5900/tcp
sudo firewall-cmd --reload
```

## Configure zram
```bash
sudo dnf install zram-generator
sudo tee /etc/systemd/zram-generator.conf << EOF
[zram0]
zram-size = min(ram / 2, 4096)
EOF
```

## Configure Ollama + Open WebUI
1. create relevant directories
```bash
sudo mkdir -p /srv/ollama-oi/{ollama,data}
```
2. create quadlet for container
```bash
sudo tee /etc/containers/systemd/ollama-oi.container << EOF
[Unit]
Description=ollama-oi

[Container]
Image=ghcr.io/open-webui/open-webui:ollama

Volume=/srv/ollama-oi/data:/app/backend/data:z
Volume=/srv/ollama-oi/ollama:/root/.ollama:z

Environment=WEBUI_AUTH=False

PublishPort=53000:8080

[Install]
WantedBy=multi-user.target
EOF
```
3. generate the systemd service
```bash
sudo systemctl daemon-reload
```
4. start the ollama-oi service
```bash
sudo systemctl start ollama-oi.service
```

## Configure qBittorrent
1. create **downloads** directory
```bash
sudo mkdir -p /srv/qbittorrent/downloads
sudo chown -R bee:bee /srv/qbittorrent/downloads
```
2. create **config** directory and default config
```bash
sudo mkdir -p /srv/qbittorrent/config/qBittorrent/config
sudo tee /srv/qbittorrent/config/qBittorrent/config/qBittorrent.conf << EOF
[BitTorrent]
Session\AddTorrentStopped=true
Session\DefaultSavePath=/downloads
Session\Port=56881
Session\TempPath=/downloads/temp

[Preferences]
General\Locale=en
WebUI\AuthSubnetWhitelist=10.88.0.0/16, 192.168.0.0/24
WebUI\AuthSubnetWhitelistEnabled=true
WebUI\LocalHostAuth=false
EOF

sudo chown -R bee:bee /srv/qbittorrent/config
```
3. open ports on firewall
```bash
sudo firewall-cmd --permanent --add-port 56881/tcp
sudo firewall-cmd --permanent --add-port 56881/udp

sudo firewall-cmd --reload
```
4. create quadlet for container
```bash
sudo tee /etc/containers/systemd/qbittorrent.container << EOF
[Unit]
Description=qbittorrent-nox

[Container]
Image=docker.io/qbittorrentofficial/qbittorrent-nox:latest

Volume=/srv/qbittorrent/config:/config:z
Volume=/srv/qbittorrent/downloads:/downloads:z

Environment=PUID=$(id -u bee)
Environment=PGID=$(id -g bee)
Environment=TZ=America/Toronto
Environment=TORRENTING_PORT=56881
Environment=QBT_LEGAL_NOTICE=confirm
Environment=QBT_WEBUI_PORT=58080

PublishPort=56881:56881
PublishPort=56881:56881/udp

[Install]
WantedBy=multi-user.target
EOF
```
5. generate the systemd service
```bash
sudo systemctl daemon-reload
```
6. start the qbittorrent service
```bash
sudo systemctl start qbittorrent.service
```
7. go to cockpit to find the initial password in the running container's log

## Create a Root Certificate Authority (CA)
1. create a directory for CA
```bash
sudo mkdir -p /srv/root-ca
cd /srv/root-ca
```
2. generate root CA private key
```bash
sudo openssl genrsa -aes256 -out rootCA.key 4096
```
3. create root CA certificate
```bash
sudo openssl req -x509 -new -nodes -key rootCA.key -sha256 -days 3650 -out rootCA.crt
```
4. generate private key for nasberry
```bash
sudo openssl genrsa -out nasberry.key 2048
```
5. createa CSR for nasberry
```bash
sudo openssl req -new -key nasberry.key -out nasberry.csr
```
6. create an OpenSSL configuration file
```bash
sudo tee nasberry.ext << EOF
authorityKeyIdentifier=keyid,issuer
basicConstraints=CA:FALSE
keyUsage = digitalSignature, nonRepudiation, keyEncipherment, dataEncipherment
subjectAltName = @alt_names

[alt_names]
DNS.1 = nasberry
IP.1 = 192.168.0.254
EOF
```
7. sign the CSR with the root key
```bash
sudo openssl x509 -req -in nasberry.csr -CA rootCA.crt -CAkey rootCA.key -CAcreateserial -out nasberry.crt -days 365 -sha256 -extfile nasberry.ext
```
8. deploy nasberry key and certificate
```bash
sudo mkdir -p /srv/nginx-proxy/ssl/{key,cert}

sudo cp nasberry.key /srv/nginx-proxy/ssl/key/nasberry.key
sudo chmod 600 /srv/nginx-proxy/ssl/key/nasberry.key

sudo cp nasberry.crt /srv/nginx-proxy/ssl/cert/nasberry.crt
sudo chmod 644 /srv/nginx-proxy/ssl/cert/nasberry.crt
```
9. apply the SELinux context
```bash
sudo restorecon -RFv /srv/nginx-proxy/ssl/key/nasberry.key
sudo restorecon -RFv /srv/nginx-proxy/ssl/cert/nasberry.crt
```

## Configure Nginx Reverse Proxy
1. install nginx
```bash
sudo dnf install nginx
```
2. create a config file
```bash
sudo tee /etc/nginx/conf.d/nasberry.conf << EOF
server {
    listen 80;
    server_name nasberry;

    # Redirect all HTTP requests to HTTPS
    return 301 https://$host$request_uri;
}

server {
    listen 443 ssl;
    server_name nasberry;

    ssl_certificate /srv/nginx-proxy/ssl/cert/nasberry.crt;
    ssl_certificate_key /srv/nginx-proxy/ssl/key/nasberry.key;

    ssl_protocols TLSv1.2 TLSv1.3;
    ssl_prefer_server_ciphers on;

    # ollama open-webui
    location / {
        proxy_pass http://localhost:53000/;

        proxy_set_header Host $host;
        proxy_set_header X-Forwarded-Proto $scheme;

        proxy_http_version 1.1;
        proxy_buffering off;
        proxy_set_header Upgrade $http_upgrade;
        proxy_set_header Connection "upgrade";
    }

    # cockpit
    location /adm/ {
        proxy_pass https://localhost:9090/adm/;

        proxy_set_header Host $host;
        proxy_set_header X-Forwarded-Proto $scheme;

        proxy_http_version 1.1;
        proxy_buffering off;
        proxy_set_header Upgrade $http_upgrade;
        proxy_set_header Connection "upgrade";

        gzip off;
    }

    # qBittorrent
    location /qbt/ {
        proxy_pass http://localhost:58080/;

        proxy_set_header Host              $proxy_host;
        proxy_set_header X-Forwarded-For   $proxy_add_x_forwarded_for;
        proxy_set_header X-Forwarded-Host  $http_host;
        proxy_set_header X-Forwarded-Proto $scheme;

        proxy_http_version 1.1;
        proxy_buffering off;
        proxy_set_header Upgrade $http_upgrade;
        proxy_set_header Connection "upgrade";
    }
}
EOF
```
3. configure cockpit
```bash
# https://cockpit-project.org/external/wiki/Proxying-Cockpit-over-NGINX
sudo tee /etc/cockpit/cockpit.conf << EOF
[WebService]
Origins = https://nasberry wss://nasberry
ProtocolHeader = X-Forwarded-Proto
UrlRoot=/adm
EOF
```
4. enable nginx service
```bash
sudo systemctl enable nginx.service
```

## Configure Samba
1. install samba
```bash
sudo dnf install samba
```
2. set a samba password
```bash
sudo smbpasswd -a peter
```
3. create directories
```bash
sudo mkdir -p /data/share
sudo chown -R peter:peter /data/share
sudo restorecon -RFv /data/share
```
4. configure firewall
```bash
sudo firewall-cmd --permanent --add-service samba
sudo firewall-cmd --reload
```
5. edit /etc/samba/smb.conf
```bash
sudo tee /etc/samba/smb.conf << EOF
[global]
   workgroup = HOME
   server string = Samba Server %v
   security = user
   map to guest = Bad User
   dns proxy = no
   log file = /var/log/samba/log.%m
   max log size = 1000

[Share]
   comment = Share
   path = /data/share
   browsable = yes
   writable = no
   read only = yes
   public = no
   valid users = peter
EOF
```
6. test and enable samba
```bash
sudo testparm
sudo systemctl enable --now smb nmb
```
## Remove unused packages and residues
```bash
sudo dnf remove rhc insights-client

sudo userdel yggdrasil
sudo userdel yggdrasil-worker

sudo groupdel yggdrasil
sudo groupdel yggdrasil-worker
```

---

# Alternative Setup: Fedora-based Variant

The sections below describe an alternative Fedora Everything-based
setup for *nasberry*. Where it conflicts with the RHEL 10 setup above
(partition table, torrent tool, Samba configuration, networking),
choose one variant.

## Preparation (Fedora variant)

- download the Everything iso from https://alt.fedoraproject.org/
- burn the iso to usb key

```bash
sudo dd bs=4M if=/path/to/Fedora-Everything-netinst-x86_64-XYZ.iso of=/dev/sdx status=progress && sync
```

## System Installation (Fedora variant)

- name the system *nasberry*
- partition the ssd

| size | mount point        | type  |
|------|--------------------|-------|
| 512M | /boot/efi          | vfat  |
| REST | /{@, @home, @data} | btrfs |

- create an administrative account, admin (DO NOT create regular user accounts)
- do not install weak dependencies

```bash
echo "install_weak_deps=False" >> /etc/dnf/dnf.conf
```

- use static configuration

```bash
sudo dnf remove NetworkManager dhcp-client
```

```
/etc/systemd/network/20-wired.network

[Match]
Name=enp1s0

[Network]
Address=192.168.0.254/24
Gateway=192.168.0.1
DNS=192.168.0.1
```

```bash
sudo systemctl enable systemd-networkd
```

## Configure BitTorrent with transmission

- install transmission daemon

```bash
sudo dnf install transmission-daemon
```

- create directories

```bash
sudo mkdir -p /data/torrents/{incomplete,download}
sudo chown -R transmission /data/torrents/{incomplete,download}
```

- configure settings

```json
{
    "download-dir": "/data/torrents/download",
    "incomplete-dir": "/data/torrents/incomplete",
    "peer-port": 51414,
    "rpc-host-whitelist": "nasberry",
    "rpc-whitelist": "127.0.0.1,192.168.0.*",
}
```

- firewall

```bash
sudo firewall-cmd --permanent --add-port 9091/tcp
sudo firewall-cmd --permanent --add-port=51414/tcp
sudo firewall-cmd --reload
```

- start transmission daemon

```bash
sudo systemctl enable transmission-daemon
```

## Configure Samba with multiple users

- install samba

```bash
sudo dnf install samba samba-client
```

- create users

```bash
sudo useradd -r -s /sbin/nologin peter
sudo useradd -r -s /sbin/nologin michelle
sudo useradd -r -s /sbin/nologin yvonne
sudo useradd -r -s /sbin/nologin yvette

sudo smbpasswd -a peter
sudo smbpasswd -a michelle
sudo smbpasswd -a yvonne
sudo smbpasswd -a yvette
```

- create a samba group

```bash
sudo groupadd sambausers
```

- add users to the group

```bash
sudo usermod -aG sambausers peter
sudo usermod -aG sambausers michelle
sudo usermod -aG sambausers yvonne
sudo usermod -aG sambausers yvette
```

- create directories

```bash
sudo mkdir -p /data/share/{peter,michelle,yvonne,yvette}

sudo chown -R peter    /data/share/peter
sudo chown -R michelle /data/share/michelle
sudo chown -R yvonne   /data/share/yvonne
sudo chown -R yvette   /data/share/yvette
```

- configure SELinux

```bash
sudo semanage fcontext -a -t samba_share_t "/data/torrents/download(/.*)?"
sudo restorecon -Rv /data/torrents/download

sudo semanage fcontext -a -t samba_share_t "/data/torrents/incomplete(/.*)?"
sudo restorecon -Rv /data/torrents/incomplete

sudo semanage fcontext -a -t samba_share_t "/data/share(/.*)?"
sudo restorecon -Rv /data/share
```

- configure firewall

```bash
sudo firewall-cmd --permanent --add-service=samba
sudo firewall-cmd --reload
```

- edit /etc/samba/smb.conf

```
[global]
   workgroup = HOME
   server string = Samba Server %v
   security = user
   map to guest = Bad User
   dns proxy = no
   log file = /var/log/samba/log.%m
   max log size = 1000

[Downloads]
   comment = Torrent Downloads
   path = /data/torrents/download
   browsable = yes
   writable = no
   read only = yes
   public = no
   valid users = @sambausers

[Peter]
   comment = Peter's Private Share
   path = /data/share/peter
   browsable = yes
   writable = yes
   guest ok = no
   read only = no
   public = no
   valid users = peter
```

- test and enable Samba

```bash
sudo testparm
sudo systemctl enable smb nmb
```

## Configure Virtualization with virt-install

- install virtualization packages

```bash
sudo dnf install qemu-kvm libvirt-daemon-kvm libvirt-client virt-install
```

- start and enable the libvirtd service

```bash
sudo systemctl start libvirtd
sudo systemctl enable libvirtd
```

- install a vm

```bash
virt-install \
--name fedora40-server \
--memory 2048 \
--vcpus 1 \
--disk path=~/.local/share/libvirt/images/fedora40-server.qcow2,size=20 \
--cdrom ~/path/to/your/fedora40-server.iso \
--os-variant fedora40 \
--graphics vnc,listen=0.0.0.0,password=foobar \
--noautoconsole
```

- prepare to connect to vm

```bash
virsh list

# :0 → port 5900
# :1 → port 5901
virsh vncdisplay fedora40-server

# open firewall port
sudo firewall-cmd --permanent --add-port=5900/tcp
sudo firewall-cmd --reload
```

- connect from macOS using Screen Sharing

```
vnc://<your-server-ip>:5900
```
