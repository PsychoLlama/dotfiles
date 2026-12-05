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
      })
    ];
  };
}
