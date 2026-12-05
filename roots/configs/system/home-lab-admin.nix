# Makes the machine an admin of the home lab: how its hosts are reached and
# known, and the identity its secrets are encrypted to.
{
  host,
  user,
  platform,
  root,
  define,
  ...
}:

let
  inherit (host) nixos;
  inherit (platform) secrets;
  inherit (root.profiles.home-lab) lab;
in

{
  unit = define.component {
    uses = {
      inherit lab;
      username = user.name;
    };

    provides = { lab, username }: [
      # My identity, made by `unlock`. It reads and edits every secret,
      # here as in the lab.
      (secrets.admin lab.admin)

      (nixos.module (
        { lib, ... }:

        let
          # The algorithm each pinned key is of: the first word of it.
          host-key-types = lib.unique (
            map (key: lib.head (lib.splitString " " key)) (lib.concatLists (lib.attrValues lab.hosts))
          );
        in

        {
          nix.settings = {
            trusted-users = [ username ]; # Needed by `colmena`.
            builders-use-substitutes = true;
          };

          programs.ssh = {
            extraConfig = ''
              # UniFi U6-Lite. It runs Dropbear, which has only an RSA host
              # key and knows no post-quantum signature.
              Host access-point.${lab.host-domain}
                User admin

              # The lab's machines, by tailnet or LAN name. Each proves
              # itself with a key of a type pinned below, and no other.
              Host ${lib.concatStringsSep " " (lib.attrNames lab.hosts)} *.${lab.host-domain} !access-point.${lab.host-domain}
                User root
                HostKeyAlgorithms ${lib.concatStringsSep "," host-key-types}
            '';

            # Under the LAN name too: it is the way in when the tailnet is
            # down, which is no time to be asked about an unknown key.
            knownHosts = lib.concatMapAttrs (
              name: keys:
              lib.listToAttrs (
                lib.imap1 (
                  index: publicKey:
                  lib.nameValuePair "${name}-${toString index}" {
                    hostNames = [
                      name
                      "${name}.${lab.host-domain}"
                    ];

                    inherit publicKey;
                  }
                ) keys
              )
            ) lab.hosts;
          };
        }
      ))
    ];
  };
}
