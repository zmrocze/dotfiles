{ inputs }:
{
  pure = rec {
    # Embed a home-manager module (for user `extraSpecialArgs.username`) into a system configuration.
    # `hmSystemModule` is home-manager's system integration module, nixosModules or darwinModules.
    hm-module-2-system-module =
      {
        hmSystemModule,
        hm-module,
        extraSpecialArgs,
      }:
      {
        imports = [ hmSystemModule ];
        home-manager = {
          useGlobalPkgs = true;
          inherit extraSpecialArgs;
          users = {
            "${extraSpecialArgs.username}" = hm-module;
          };
        };
      };
    hm-module-2-nixos-module =
      args:
      hm-module-2-system-module (
        args // { hmSystemModule = inputs.home-manager.nixosModules.home-manager; }
      );
    hm-module-2-darwin-module =
      args:
      hm-module-2-system-module (
        args // { hmSystemModule = inputs.home-manager.darwinModules.home-manager; }
      );
  };
  overlay' = _: { };
}
