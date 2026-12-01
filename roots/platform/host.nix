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
in

{
  scope = define.scope { };

  name = define.fact {
    scope = host.scope;
    type = t.str;
    allow-unread = true;
  };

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
