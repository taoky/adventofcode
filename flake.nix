{
  description = "Advent of Code C++ workspace";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-25.11";

  outputs = { self, nixpkgs }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = nixpkgs.lib.genAttrs systems;
    in
    {
      devShells = forAllSystems
        (system:
          let
            pkgs = import nixpkgs { inherit system; };
          in
          {
            default = pkgs.mkShell {
              packages = with pkgs; [
                clang
                clang-tools
                include-what-you-use
                meson
                ninja
                pkg-config
                cmake
                gdb
                python3
                pre-commit
              ];

              shellHook = ''
                export CC=clang
                export CXX=clang++
              '';
            };
          });

      formatter = forAllSystems (system:
        let pkgs = import nixpkgs { inherit system; };
        in pkgs.alejandra);
    };
}
