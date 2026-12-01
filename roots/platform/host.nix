# A machine, and what is true of all of it.
{
  types,
  nixpkgs,
  root,
  self,
  define,
  ...
}:

let
  host = self;
  t = types;
  inherit (root) nixos;

  fact =
    type:
    define.fact {
      scope = host.scope;
      inherit type;
      allow-unread = true;
    };
in

{
  scope = define.scope { };

  name = fact t.str;

  instance = host.scope.instance (input: {
    label = input.name;

    type.name = host.name.type;

    includes = [
      (host.name input.name)

      (nixos.module { networking.hostName = input.name; })
      nixos.unit
    ];
  });
}
