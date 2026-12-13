# Makes the machine an admin of the home lab: the key it logs in with, how
# its hosts are reached and known, and the identity its secrets are
# encrypted to.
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
        { config, lib, ... }:

        let
          # The key the lab's hosts let in as root. The machine makes it and
          # it never leaves: home-lab is told the public half, `${key}.pub`.
          key = "${config.users.users.${username}.home}/.ssh/home-lab";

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

          # No passphrase: nobody is there to choose one. The disk it is on
          # is encrypted.
          systemd.services.home-lab-key = {
            description = "Make the key the home lab is administered with";
            wantedBy = [ "multi-user.target" ];
            unitConfig.ConditionPathExists = "!${key}";

            serviceConfig = {
              Type = "oneshot";
              User = username;
              UMask = "0077";
            };

            script = ''
              mkdir --parents ${dirOf key}

              ${lib.getExe' config.programs.ssh.package "ssh-keygen"} -q \
                -t mldsa44-ed25519 -N "" -C ${username}@${config.networking.hostName} -f ${key}
            '';
          };

          programs.ssh = {
            extraConfig = ''
              # UniFi U6-Lite. It runs Dropbear, which knows no post-quantum
              # signature, nor ECDSA: RSA is the strongest key it takes.
              Host access-point.${lab.host-domain}
                User admin
                IdentityFile ~/.ssh/id_rsa
                IdentitiesOnly yes

              # The lab's machines, by tailnet or LAN name. Each proves
              # itself with a key of a type pinned below, and no other. They
              # are shown this machine's key and none from the agent.
              Host ${lib.concatStringsSep " " (lib.attrNames lab.hosts)} *.${lab.host-domain} !access-point.${lab.host-domain}
                User root
                HostKeyAlgorithms ${lib.concatStringsSep "," host-key-types}
                IdentityFile ${key}
                IdentitiesOnly yes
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
