# Edit this configuration file to define what should be installed on
# your system. Help is available in the configuration.nix(5) man page, on
# https://search.nixos.org/options and in the NixOS manual (`nixos-help`).

{ config, lib, pkgs, ... }:

let
 unstableTarball =
   fetchTarball
     https://github.com/NixOS/nixpkgs-channels/archive/nixpkgs-unstable.tar.gz;
in
{
  imports =
    [
      ./hardware-configuration.nix
    ];

  nixpkgs.config = {
    packageOverrides = pkgs: {
      unstable = import unstableTarball {
        config = config.nixpkgs.config;
      };
    };
  };

  boot.loader.systemd-boot.enable = true;
  boot.loader.efi.canTouchEfiVariables = true;

  networking.hostName = "arrakis";
  time.timeZone = "America/Denver";

  services.xserver.xkb.layout = "us";

  environment.systemPackages = with pkgs; [
    pkgs.emacs
    pkgs.mosh 
    pkgs.git
    pkgs.keychain
    pkgs.screen
    pkgs.bind
    pkgs.wakelan
    unstable.htop
    unstable.acme-sh
    unstable.jq    
  ];

  programs.zsh.enable = true;

  users.users.craig = {
     isNormalUser = true;
     shell = pkgs.zsh;
     extraGroups = [ "wheel" "cron" ];
     openssh.authorizedKeys.keys = [
       "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIANA5nbUglGbrSDJuXg+POTOQahpt6fqnbQyEditR3Zb craigswank@Craigs-MacBook-Pro-2.local"
       "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIKl0QUrClfkHvvN4HQIHH7KjgshLVCBQZnfoJKtGov/i craig@trantor"
       "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAtQEzzTxy/ay4aZlZDnjXcj6xSElp4WhhL9Zc6a8pau craig@terminus"
       "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIP8bzpDmgoIgDQCI6UFPW0DG7jMnwuL6bBxMAyjPCWMR craig@Craigs-MBP.localdomain"
       "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAII5lmDgl/c8lSdGLLz4umHD52n+ry8QGrmeAlM/wXsqh craig@aurora.local"
       "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIJLzd+pCkalkN3qTivzIgoZTdvAotTp3FPLs/pBt0uQW craig@yavin"
     ];
  };

  users.users.quimby = {
    isNormalUser = true;
    home = "/home/quimby";
    description = "Quimby";
    shell = pkgs.zsh;
    extraGroups = [];
  };

  users.users.proxy = {
    isNormalUser = true;
    home = "/home/proxy";
    description = "Proxy";
    shell = pkgs.zsh;
    extraGroups = [];
  };

  services.openssh = {
    enable = true;
    settings = {
      PermitRootLogin = "no";
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
    };
  };

  # The router forwards WAN:5440 to port 22 here, so sshd sees real source IPs.
  services.fail2ban = {
    enable = true;
    maxretry = 5;
    bantime = "1h";
    bantime-increment.enable = true;
    ignoreIP = [ "192.168.88.0/24" "fdf9:1a93:5ec1:425b::/64" ];
  };

  # Receive the MikroTik's remote syslog and store it in journald
  # (journalctl -t mikrotik). Local messages arriving via journald's syslog
  # socket hit the empty default ruleset and are dropped, so nothing loops.
  #
  # The router's remote action uses bsd-syslog=no, so each packet is just
  # "topics message" (e.g. "system,error,critical login failure ...") with no
  # PRI header. Severity is taken from the topics; omjournal templates can't
  # use variables, hence one template per PRIORITY.
  services.rsyslogd = {
    enable = true;
    defaultConfig = "";
    extraConfig =
      let
        template = priority: ''
          template(name="mikrotik${toString priority}" type="list") {
            constant(value="mikrotik" outname="SYSLOG_IDENTIFIER")
            constant(value="${toString priority}" outname="PRIORITY")
            property(name="rawmsg" outname="MESSAGE")
            property(name="rawmsg" outname="MIKROTIK_TOPICS" regex.expression="^([^ ]+) " regex.type="ERE" regex.submatch="1")
          }
        '';
      in
      ''
        module(load="imudp")
        module(load="omjournal")
        $AllowedSender UDP, 192.168.88.1

        ${lib.concatMapStrings template [ 2 3 4 6 ]}
        ruleset(name="router") {
          if re_match($rawmsg, "^[^ ]*,critical") then action(type="omjournal" template="mikrotik2")
          else if re_match($rawmsg, "^[^ ]*,error") then action(type="omjournal" template="mikrotik3")
          else if re_match($rawmsg, "^[^ ]*,warning") then action(type="omjournal" template="mikrotik4")
          else action(type="omjournal" template="mikrotik6")
        }

        input(type="imudp" port="514" ruleset="router")
      '';
  };

  networking.firewall = {
    allowedTCPPorts = [ 22 80 443 631 2049 3333 3334 5355 6111 6114 8000 8080 50051 50100 ];
    allowedUDPPorts = [ 514 631 5353 ];
    allowedUDPPortRanges = [
      { from = 60000; to = 61000; }
    ];
  };

  services.avahi = { 
    enable = true; 
    nssmdns4 = true; 
    ipv4 = true;
    ipv6 = true;
    publish = {
      enable = true;
      addresses = true;
      workstation = true;
      userServices = true;
    };
    # Advertise the Samba share so it shows up in the macOS Finder sidebar
    extraServiceFiles.smb = ''
      <?xml version="1.0" standalone='no'?>
      <!DOCTYPE service-group SYSTEM "avahi-service.dtd">
      <service-group>
        <name replace-wildcards="yes">%h</name>
        <service>
          <type>_smb._tcp</type>
          <port>445</port>
        </service>
        <service>
          <type>_device-info._tcp</type>
          <port>0</port>
          <txt-record>model=RackMac</txt-record>
        </service>
      </service-group>
    '';
  };

  # SMB share of /mnt/music for the Macs (Logic, Transcribe).
  # Set the share password once with: sudo smbpasswd -a craig
  services.samba = {
    enable = true;
    openFirewall = true;
    settings = {
      global = {
        "server string" = "arrakis";
        "server min protocol" = "SMB3";
        "security" = "user";
        "map to guest" = "never";
        "hosts allow" = "192.168.88. 127.0.0.1 ::1 fdf9:1a93:5ec1:425b::/64 fe80::/10";
        "hosts deny" = "ALL";
        # macOS interoperability: store Finder metadata and resource forks
        # in xattrs and map characters that are illegal on SMB
        "vfs objects" = "catia fruit streams_xattr";
        "fruit:metadata" = "stream";
        "fruit:model" = "MacSamba";
        "fruit:posix_rename" = "yes";
        "fruit:veto_appledouble" = "no";
        "fruit:nfs_aces" = "no";
        "fruit:wipe_intentionally_left_blank_rfork" = "yes";
        "fruit:delete_empty_adfiles" = "yes";
      };
      music = {
        path = "/mnt/music";
        browseable = "yes";
        "read only" = "no";
        "valid users" = "craig";
        "create mask" = "0644";
        "directory mask" = "0755";
      };
    };
  };

  services.cron = {
    enable = true;
    systemCronJobs = [
      "0 2 1 * *	root	/root/bin/certs.sh >> /var/log/certs.log 2>&1"
      "0 * * * *	craig	${pkgs.systemd}/bin/systemd-cat -t dyn --stderr-priority=err /home/craig/bin/dyn.sh"
    ];
  };

  systemd.services.quimby = {
    description = "quimby";

    # homekit's mDNS announcement fails if quimby starts before the
    # network is up, so wait for it.
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];

    serviceConfig = {
      User = "quimby";
      EnvironmentFile=/home/quimby/env;
      WorkingDirectory=/home/quimby;
      ExecStart = "/usr/local/bin/quimby serve";
      # quimby exits when the homekit server fails (e.g. mDNS responder
      # stopped), which replaces the old nightly restart cron job.
      Restart = "on-failure";
      RestartSec = 10;
    };

    wantedBy = [ "default.target" ];
  };  

  systemd.services.quimby.enable = true;

  systemd.services.proxy = {
    description = "proxy";

    serviceConfig = {
      User = "proxy";
      EnvironmentFile=/home/proxy/env;
      WorkingDirectory=/mnt/documents/www;
      ExecStart = "/usr/local/bin/proxy";
      Restart = "on-failure";
      AmbientCapabilities="CAP_NET_BIND_SERVICE";
    };

    wantedBy = [ "default.target" ];
  };

  systemd.services.granny = {
    description = "granny";
    
    serviceConfig = {
      User = "proxy";
      WorkingDirectory=/home/proxy/granny;
      ExecStart = "/usr/local/bin/granny";
      Restart = "on-failure";
      AmbientCapabilities="CAP_NET_BIND_SERVICE";
    };

    wantedBy = [ "default.target" ];
  };

  systemd.services.astronomy = {
    description = "astronomy";

    serviceConfig = {
      User = "proxy";
      WorkingDirectory=/home/proxy;
      ExecStart = "/usr/local/bin/controller -d --longitude=-104.99 --latitude=39.73";
      Restart = "on-failure";
      AmbientCapabilities="CAP_NET_BIND_SERVICE";
    };

    wantedBy = [ "default.target" ];
  };

  systemd.services.proxy.enable = true;

  fileSystems."/mnt/music" = {
    device = "/dev/disk/by-uuid/34ebd659-f4b2-4b38-95d8-6e7922749a33";
    fsType = "ext4";
 };

  fileSystems."/mnt/documents" = {
    device = "/dev/disk/by-uuid/4c134747-97c6-4498-a2c8-b0619e46c742";
    fsType = "ext4";
  };

  # Do NOT change this value unless you have manually inspected all the changes it would make to your configuration,
  # and migrated your data accordingly.
  # For more information, see `man configuration.nix` or https://nixos.org/manual/nixos/stable/options#opt-system.stateVersion .
  system.stateVersion = "25.05"; # Did you read the comment?
}
