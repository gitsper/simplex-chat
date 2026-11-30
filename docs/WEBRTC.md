---
title: Using custom WebRTC ICE servers
revision: 01.12.2026
---

| Updated 01.12.2026 | Languages: EN, [FR](/docs/lang/fr/WEBRTC.md), [CZ](/docs/lang/cs/WEBRTC.md), [PL](/docs/lang/pl/WEBRTC.md) |

# Using custom WebRTC ICE servers in SimpleX Chat

## Deploy STUN/TURN server

For this guide, we'll be using the most featureful and battle-tested STUN/TURN server implementation – [`coturn`](https://github.com/coturn/coturn) and [`Ubuntu 20.04 LTS`](https://ubuntu.com/download/server) Linux distribution.

0. Obtain `stun.$YOUR_DOMAIN` and `turn.$YOUR_DOMAIN` certificates.

   We're using [Let's Encrypt](https://letsencrypt.org/getting-started/). Certificates are renewed every few months: copy them to the paths of `cert` and `pkey` below and restart `coturn` in a certbot deploy hook (a script in `/etc/letsencrypt/renewal-hooks/deploy/`), or TLS connections will fail when the old certificate expires.

1. Install `coturn` package from the main repository.

```sh
apt update && apt install coturn
```

2. Uncomment `TURNSERVER_ENABLED=1` from `/etc/default/coturn`:

```sh
sed -i '/TURN/s/^#//g' /etc/default/coturn
```

3. Configure `coturn` in `/etc/turnserver.conf`:

   Also, please see comments for each individual option.

```sh
# Listen for plain TURN/STUN (UDP and TCP)
listening-port=3478
# Listen for TURN over TLS on 443, which firewalls rarely block.
# Not alt-tls-listening-port: that is the alternative port of RFC 5780 NAT discovery, used only with two listening IP addresses
tls-listening-port=443
# Ports used for relayed media; open them in the firewall
min-port=49152
max-port=65535
# If the server is behind NAT (most cloud VMs), its public and private address
#external-ip=$PUBLIC_IP/$PRIVATE_IP
# Use fingerprints in the TURN messages
fingerprint
# Use long-term credentials mechanism
lt-cred-mech
# Your credentials
user=$YOUR_LOGIN:$YOUR_PASSWORD
# Your server domain
server-name=$YOUR_DOMAIN
# The default realm to be used for the users when no explicit origin/realm relationship was found
realm=$YOUR_DOMAIN
# Path to your certificates. Make sure they're readable by coturn process user/group
cert=/var/lib/turn/cert.pem
pkey=/var/lib/turn/key.pem
# Log to journalctl
syslog
# User/group which will be running coturn service
proc-user=turnserver
proc-group=turnserver
# Disable weak encryption. Do not add no-tlsv1_2: with it, coturn 4.5 and 4.6 complete no TLS connections, TLS 1.3 included
no-tlsv1
no-tlsv1_1
# Disable the telnet admin interface
no-cli
# Never relay to the server's own network: loopback, private, link-local (including cloud metadata 169.254.169.254) and multicast addresses
no-multicast-peers
denied-peer-ip=0.0.0.0-0.255.255.255
denied-peer-ip=10.0.0.0-10.255.255.255
denied-peer-ip=100.64.0.0-100.127.255.255
denied-peer-ip=127.0.0.0-127.255.255.255
denied-peer-ip=169.254.0.0-169.254.255.255
denied-peer-ip=172.16.0.0-172.31.255.255
denied-peer-ip=192.0.0.0-192.0.0.255
denied-peer-ip=192.168.0.0-192.168.255.255
denied-peer-ip=198.18.0.0-198.19.255.255
denied-peer-ip=224.0.0.0-255.255.255.255
```

   `coturn` runs as the `turnserver` user, which cannot listen on port 443 by default. Allow it:

```sh
mkdir -p /etc/systemd/system/coturn.service.d
printf '[Service]\nAmbientCapabilities=CAP_NET_BIND_SERVICE\n' > /etc/systemd/system/coturn.service.d/override.conf
systemctl daemon-reload
```

4. Start and enable `coturn` service:

```sh
systemctl enable coturn && systemctl start coturn
```

5. Optionally, if using `ufw` firewall, open relevant ports:

- **3478** – "plain" TURN/STUN;
- **443** – TURN/STUN over TLS, which can bypass firewalls;
- **49152:65535** – port range that Coturn will use by default for TURN relay.

```sh
# For Ubuntu
sudo ufw allow 3478 && \
sudo ufw allow 443 && \
sudo ufw allow 49152:65535/tcp && \
sudo ufw allow 49152:65535/udp

# For Fedora
sudo firewall-cmd --permanent --add-port=3478/tcp && \
sudo firewall-cmd --permanent --add-port=3478/udp && \
sudo firewall-cmd --permanent --add-port=443/tcp && \
sudo firewall-cmd --permanent --add-port=443/udp && \
sudo firewall-cmd --permanent --add-port=49152:65535/tcp && \
sudo firewall-cmd --permanent --add-port=49152:65535/udp && \
sudo firewall-cmd --reload
```

   On a cloud VM, also open these ports in the provider's firewall (security group or security list).

## Configure mobile apps

To configure your mobile app to use your server:

1. Open `Settings / Network & Servers / WebRTC ICE servers` and switch toggle `Configure ICE servers`.

2. Enter all server addresses in the field, one per line, for example:

```
stun:turn.example.com:3478
turn:username:password@turn.example.com:3478?transport=udp
turn:username:password@turn.example.com:3478?transport=tcp
turns:username:password@turn.example.com:443?transport=tcp
```

   - Each address must include the port.
   - This list replaces the preset servers of the app, so include a `stun:` address too.
   - List UDP first: a call relayed over TCP or TLS freezes on packet loss, as lost packets are resent before the following ones are delivered. TCP and TLS on 443 are for networks that block UDP.

3. Tap `Test servers` to check that each server replies and, for TURN servers, that the user name and password work (Android and desktop apps).

This is it - you now can make audio and video calls via your own server, without sharing any data with our servers (other than the key exchange with your contact in E2E encrypted messages).

## Troubleshoot

- **Determine if server is available**:

  Run this command in your terminal:

  ```sh
  ping <your_ip_or_domain>
  ```

  If packets are being transmitted, the server is up!

- **Determine if ports are open**:

  Run this command in your terminal:

  ```sh
  nc -zvw10 <your_ip_or_domain> 3478 443
  ```

  You should see:

  ```
  Connection to <your_ip_or_domain> 3478 port [tcp/*] succeeded!
  Connection to <your_ip_or_domain> 443 port [tcp/https] succeeded!
  ```

- **Test STUN/TURN connectivity**:

  1. Go to [IceTest](https://icetest.info/).

  2. In **Build up ICE Server List** section, add:

     <img src="./stun_1.png">

     - `STUN: stun:<your_ip_or_domain>:<port>` and hit `Add STUN`
     - `TURN: turn:<your_ip_or_domain>:<port>`, `Username: <your_login>`, `Credential: <your_pass>` and hit `Add TURN`

     Where `<port>` is 3478.

  3. You should see your servers in **ICE server list** section. If everything is set up correctly, hit `Start test`:

     <img src="./stun_2.png">

  4. In **Results** section, you should see something like this:

     <img src="./stun_3.png">

     If results show `srflx` and `relay` candidates, everything is set up correctly!
