# Export the macOS system trust store to a PEM bundle for tools that don't read the keychain.
#
# Native macOS apps and Go programs verify TLS through the keychain. Everything with its own root
# list doesn't: the nix-daemon and fetchers inside nix builds, nix git/curl, pip, node, and the
# Colima VM. They don't see CAs that were added to the system keychain locally, so they reject
# hosts signed by such a CA. This module exports what macOS trusts at system level
#   Apple's system roots + /Library/Keychains/System.keychain  ->  /etc/ssl/keychain/ca-bundle.pem
# and points those tools at it.
#
# Pure on purpose: nix only sees paths and a script, the certificates are read at runtime, so none
# of them land in this repo or in /nix/store, and the config evaluates on any machine.
{ config, ... }:
let
  rootsKeychain = "/System/Library/Keychains/SystemRootCertificates.keychain";
  systemKeychain = "/Library/Keychains/System.keychain";
  bundleDir = "/etc/ssl/keychain";
  bundle = "${bundleDir}/ca-bundle.pem";

  # Writes via a temp file + mv, so readers never see a half-written bundle.
  # Note: `security find-certificate` exports certificates regardless of their trust settings.
  makeBundle = ''
    mkdir -p ${bundleDir}
    /usr/bin/security find-certificate -a -p ${rootsKeychain} ${systemKeychain} > ${bundle}.tmp
    chmod 644 ${bundle}.tmp
    mv ${bundle}.tmp ${bundle}
  '';

  # tools that don't find the bundle on their own
  caEnv = {
    NIX_SSL_CERT_FILE = bundle; # nix tools; also picked up by the nix-daemon, see below
    SSL_CERT_FILE = bundle; # openssl-based tools
    REQUESTS_CA_BUNDLE = bundle; # python requests
    PIP_CERT = bundle; # pip
    NODE_EXTRA_CA_CERTS = bundle; # node / npm
  };
in
{
  # 1. Generate the bundle: on every switch, at boot, and whenever the system keychain changes
  #    (a CA added or replaced). Apple's root keychain sits on the read-only system volume, so
  #    macOS root updates are picked up at the next switch or reboot.
  system.activationScripts.postActivation.text = makeBundle;
  launchd.daemons.ca-bundle = {
    script = makeBundle;
    serviceConfig = {
      RunAtLoad = true;
      WatchPaths = [ systemKeychain ];
    };
  };

  # 1. Shells. nix-darwin derives the nix-daemon's NIX_SSL_CERT_FILE from
  #    environment.variables.NIX_SSL_CERT_FILE, so this also covers the daemon's own downloads and
  #    the fixed-output fetchers inside builds (they inherit NIX_SSL_CERT_FILE from the daemon).
  environment.variables = caEnv;
  nix.settings.ssl-cert-file = bundle;

  # 2. Credentials for nix downloads from hosts that need a login. /etc/nix/netrc is created by
  #    hand, root-owned, mode 600, lines like `machine <host> login <user> password <password>`.
  #    It must never be in this repo or in /nix/store.
  nix.settings.netrc-file = "/etc/nix/netrc";

  # 3. GUI apps and launchd agents (set via `launchctl setenv` at login; affects processes started
  #    after that).
  launchd.user.envVariables = caEnv;

  # 4. Colima VM: mount the bundle read-only and add it to the VM's trust store on every start, so
  #    the docker daemon in the VM trusts the same CAs.
  #    /etc is a symlink to /private/etc on macOS, so the real path is mounted.
  #    Setting `mounts` replaces colima's default (the home directory), so it is listed again.
  home-manager.users.${config.username}.services.colima.profiles.default.settings = {
    mounts = [
      {
        location = "~";
        writable = true;
      }
      {
        location = "/private${bundleDir}";
        writable = false;
      }
    ];
    provision = [
      {
        mode = "system";
        script = ''
          cp /private${bundle} /usr/local/share/ca-certificates/host-ca-bundle.crt
          update-ca-certificates
          systemctl try-restart docker
        '';
      }
    ];
  };
}
