{
	inputs = {
		nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
		nixos-hardware = {
			url = "github:NixOS/nixos-hardware";
			inputs.nixpkgs.follows = "nixpkgs";
		};
		nixGL.url = "github:nix-community/nixGL";
		wm.url = "path:../packages/wm";
		filnix.url = "github:mbrock/filnix";
		formal-twitter = {
			url = "github:SKyletoft/formal-twitter/qwen-4-35b-loop1";
			inputs.nixpkgs.follows = "nixpkgs";
		};
	};

	outputs = { self, nixpkgs, nixos-hardware, nixGL, wm, filnix, formal-twitter }@args: {
		nixosConfigurations = {

			medusa = nixpkgs.lib.nixosSystem rec {
				system = "x86_64-linux";
				specialArgs = args // {
					waylandSupport = true;
					windowsFonts   = false;
					nativeBuild    = true;
					nativeArch     = "znver4";
					flatpak        = false;
				};
				modules = [
					../medusa.nix
					../common-system.nix
					./medusa-hardware.nix
					wm.outputs.nixosModules.${system}.hyprland
				];
			};

			medea = nixpkgs.lib.nixosSystem rec {
				system = "x86_64-linux";
				specialArgs = args // {
					waylandSupport = true;
					windowsFonts   = false;
					nativeBuild    = true;
					nativeArch     = "alderlake";
					flatpak        = false;
				};
				modules = [
					../medea.nix
					../common-system.nix
					./medea-hardware.nix
					nixos-hardware.nixosModules.lenovo-thinkpad-x1-yoga-7th-gen
					wm.outputs.nixosModules.${system}.hyprland
				];
			};

			persephone = nixpkgs.lib.nixosSystem {
				system = "x86_64-linux";
				specialArgs = args // {
					waylandSupport = true;
					windowsFonts   = false;
					nativeBuild    = false;
					flatpak        = false;
				};
				modules = [
					../persephone.nix
					./persephone-hardware.nix
					nixos-hardware.nixosModules.microsoft-surface-pro-intel
				];
			};

			eurydice = nixpkgs.lib.nixosSystem {
				system = "aarch64-linux";
				specialArgs = {
					filcPkgs = filnix.legacyPackages.aarch64-linux.pkgsFilc;
					formalTwitter = formal-twitter.packages.aarch64-linux.default;
				};
				modules = [
					../eurydice.nix
					../common-server.nix
					nixos-hardware.nixosModules.raspberry-pi-4
				];
			};

			orpheus = nixpkgs.lib.nixosSystem {
				system = "aarch64-linux";
				modules = [
					../orpheus.nix
					../common-server.nix
					nixos-hardware.nixosModules.raspberry-pi-4
				];
			};

			medusa-vm = nixpkgs.lib.nixosSystem {
				system = "x86_64-linux";
				specialArgs = args // {
					nativeBuild    = true;
					nativeArch     = "znver4";
				};
				modules = [
					../medusa-vm.nix
					./medusa-vm-hardware.nix
					../common-server.nix
				];
			};
		};
	};
}
