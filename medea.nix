{ pkgs, ... }:

{
	imports = [ ./system/audio/dolby-balanced.nix ];

	nixpkgs.config.packageOverrides = pkgs: {
		vaapiIntel = pkgs.vaapiIntel.override { enableHybridCodec = true; };
	};

	boot.kernelParams = [ "i915.force_probe=46a6" ];
	boot.resumeDevice = "/dev/disk/by-uuid/d7d7311b-b2d6-42fe-9997-1689f2d50abc";

	systemd.sleep.settings.Sleep = {
		HibernateDelaySec = "5min";
	};

	hardware = {
		graphics = {
			enable = true;
			extraPackages = with pkgs; [
				intel-media-driver
				libva-vdpau-driver
				libvdpau-va-gl
				vpl-gpu-rt
			];
		};
		# Camera
		ipu6 = {
			enable = true;
			platform = "ipu6ep";
		};
		cpu.intel.updateMicrocode = true;
	};

	networking.hostName = "medea";

	powerManagement.powertop.enable = true;

	services = {
		power-profiles-daemon.enable = false;
		tlp = {
			pd.enable = true;
			settings = {
				TLP_PROFILE_AC = "SAV";
				TLP_PROFILE_BAT = "SAV";
				PLATFORM_PROFILE_ON_SAV = "low-power";
				CPU_ENERGY_PERF_POLICY_ON_SAV = "power";
				CPU_BOOST_ON_SAV = 0;
				CPU_HWP_DYN_BOOST_ON_SAV = 0;
				CPU_SCALING_GOVERNOR_ON_SAV = "powersave";
				RUNTIME_PM_ON_AC = "auto";
				RUNTIME_PM_ON_BAT = "auto";
				WIFI_PWR_ON_AC = "on";
				WIFI_PWR_ON_BAT = "on";
			};
		};
		printing.enable = true;
		logind.settings.Login = {
			HandleLidSwitch = "suspend-then-hibernate";
			HandleLidSwitchDocked = "ignore";
		};
	};

	environment = {
		sessionVariables.XCURSOR_THEME = "severa_cursors_2x";
		systemPackages = with pkgs; [ brightnessctl alsa-utils ];
	};

	programs.gamescope.args = [
		"--backend"
		"sdl"
		"-Sinteger"
		"-w1920"
		"-h1200"
		"-f"
		"-e"
	];

	system.stateVersion = "21.11";
}
