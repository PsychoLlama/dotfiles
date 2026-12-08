{
  platform,
  define,
  ...
}:

let
  inherit (platform.programs) speak;
in

{
  unit = define.group {
    includes = [
      speak.unit
      (speak.voice "bm_lewis")
    ];
  };
}
