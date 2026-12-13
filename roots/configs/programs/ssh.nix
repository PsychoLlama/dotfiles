# The SSH client, for everyone on the machine.
{
  host,
  define,
  ...
}:

let
  inherit (host) nixos;
in

{
  unit = define.component {
    provides = [
      (nixos.module {
        # Each pairs X25519 with a post-quantum KEM, so a recorded session
        # stays closed while either half holds. A server that offers
        # neither is refused, not negotiated down to.
        programs.ssh.kexAlgorithms = [
          "mlkem768x25519-sha256"
          "sntrup761x25519-sha512"
        ];

        # Encryption under 256-bit keys alone: a quantum search halves a
        # key's strength. Each authenticates what it encrypts, so no MAC
        # is negotiated beside it.
        programs.ssh.ciphers = [
          "chacha20-poly1305@openssh.com"
          "aes256-gcm@openssh.com"
        ];

        # Never negotiated with those ciphers. Stated so that nothing
        # offered falls below them.
        programs.ssh.macs = [ "hmac-sha2-512-etm@openssh.com" ];

        # A host is shown the key named for it and no other. One with no
        # key named is shown none, whatever the agent holds.
        programs.ssh.extraConfig = ''
          Host github.com
            IdentityFile ~/.ssh/id_ecdsa

          Host *
            IdentitiesOnly yes
            IdentityFile none
        '';
      })
    ];
  };
}
