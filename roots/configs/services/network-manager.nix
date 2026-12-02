{
  host,
  user,
  platform,
  define,
  ...
}:

let
  inherit (host) nixos;
in

{
  unit = define.component {
    uses = {
      username = user.name;
    };

    provides = { username }: [
      (nixos.module (
        { lib, ... }:

        {
          networking.networkmanager.enable = lib.mkDefault true;

          # Lets the owner switch networks without sudo.
          users.users.${username}.extraGroups = [ "networkmanager" ];
        }
      ))
    ];
  };
}
