{ config, pkgs, lib, filcPkgs, ... }:

let
	update-keys = pkgs.callPackage ./packages/update-keys.nix {};
	update-motd = pkgs.writeShellScriptBin "update-motd" ''
		rm /tmp/eurydice-status || true
		${pkgs.hyfetch}/bin/neowofetch > /tmp/eurydice-status
		${pkgs.git}/bin/git -C /etc/nixos/dots log -1 >> /tmp/eurydice-status
		echo >> /tmp/eurydice-status
		SYSTEMD_COLORS=true systemctl status nginx | head -n3 >> /tmp/eurydice-status
		SYSTEMD_COLORS=true systemctl status jellyfin | head -n3 >> /tmp/eurydice-status
		SYSTEMD_COLORS=true systemctl status mullvad-daemon | head -n3 >> /tmp/eurydice-status
		# SYSTEMD_COLORS=true systemctl status github-runner-runner1 | head -n3 >> /tmp/eurydice-status
		echo >> /tmp/eurydice-status
		cat /proc/mdstat >> /tmp/eurydice-status
	'';
	update-status = pkgs.writeShellScriptBin "update-status" ''
		${update-motd}/bin/update-motd
		rm /var/www/status -rf || true
		mkdir -p /var/www/status
		cat /tmp/eurydice-status | ${pkgs.ansi2html}/bin/ansi2html -t "Eurydice Status" > /var/www/status/index.html
		echo "<script> setTimeout(() => { window.location.reload(true); }, 60000); </script>" >> /var/www/status/index.html
	'';
	update-website = pkgs.writeShellScriptBin "update-website" ''
		set -euo pipefail
		cd /var/www
		trap 'rm -rf /var/www/.tmp-* /var/www/tmp*' EXIT

		nix_build_site() {
			site="$1"; shift
			rm -rf "/var/www/.tmp-$site"
			${pkgs.nix}/bin/nix build \
				--extra-experimental-features 'nix-command flakes' \
				--refresh \
				--out-link "/var/www/.tmp-$site" \
				"$@"
			rm -rf "/var/www/$site"
			mv -T "/var/www/.tmp-$site" "/var/www/$site"
		}

		nix_build_site samuel.kyletoft.se github:SKyletoft/samuel.kyletoft.se \
			--override-input cv github:SKyletoft/cv \
			--override-input valkompass github:SKyletoft/valkompass_2022
		nix_build_site u3836.se github:SKyletoft/u3836.se
		nix_build_site secure-passwords github:SKyletoft/secure-passwords
		nix_build_site nuschka.u3836.se github:SKyletoft/nuschka
		nix_build_site cflisp.kyletoft.se github:SKyletoft/cflisp

		old="$(readlink -f /var/www/formal-twitter || true)"
		${pkgs.nix}/bin/nix build \
			--extra-experimental-features 'nix-command flakes' \
			--refresh \
			--out-link /var/www/formal-twitter \
			github:SKyletoft/formal-twitter/qwen-4-35b-loop2
		if [ "$old" != "$(readlink -f /var/www/formal-twitter)" ]; then
			${pkgs.systemd}/bin/systemctl restart formal-twitter.service
		fi
	'';
in {
	boot = {
		supportedFilesystems.sshfs = true;
		binfmt.emulatedSystems = [ "x86_64-linux" ];
	};

	networking.hostName = "eurydice";

	fileSystems = {
		"/" = {
			device = "/dev/disk/by-label/NIXOS_SD";
			fsType = "ext4";
			options = [ "noatime" ];
		};
		"/mnt/hekate" = {
			device = "u3836@192.168.0.203:/";
			fsType = "sshfs";
			options = [
				"identityfile=/home/u3836/.ssh/id_ed25519"
				"idmap=user"
				"x-systemd.automount"
				"allow_other"
				"user"
			];
		};
	};

	environment.systemPackages = with pkgs; [
		hugo
		update-motd
		update-website
		update-status
	];

	users.users = {
		pingu = {
			isNormalUser = true;
			extraGroups = [ "wheel" ];
		};
		maky.isNormalUser = true;
		jellyfin = {
			extraGroups = [ "jellyfin" "video" ];
		};
	};

	hardware.graphics.enable = true;
	services.pulseaudio.enable = true;

	systemd.services.formal-twitter = {
		description = "Formal Twitter";
		wantedBy = [ "multi-user.target" ];
		after = [ "network.target" ];
		unitConfig.ConditionPathExists = "/var/www/formal-twitter/bin/formal-twitter";
		serviceConfig = {
			ExecStart = "/var/www/formal-twitter/bin/formal-twitter --db /var/lib/formal-twitter/twitter.db --port 8123 --frontend /var/www/formal-twitter/frontend/modern";
			ExecStopPost = pkgs.writeShellScript "formal-twitter-reset-db" ''
				if [ "$SERVICE_RESULT" = exit-code ] && [ "$EXIT_STATUS" -lt 200 ]; then
					echo "Exited with $EXIT_STATUS, deleting the database"
					${pkgs.coreutils}/bin/rm -f /var/lib/formal-twitter/twitter.db{,-wal,-shm,-journal}
				fi
			'';
			DynamicUser = true;
			StateDirectory = "formal-twitter";
			WorkingDirectory = "/var/lib/formal-twitter";
			Restart = "always";
			RestartSec = 5;
		};
	};

	services = {
		jellyfin = {
			enable = true;
			openFirewall = true;
		};
		cron = {
			enable = true;
			systemCronJobs =
				let update-keys' = "${update-keys}/bin/update-keys";
				in [
					("*/05 * * * * pingu ${update-keys'} The1Penguin")

					("0 */2 * * *  root ${update-website}/bin/update-website")
					("* * * * *    root ${update-status}/bin/update-status")
					("5 4 * * *    root systemctl reload-or-restart jellyfin.service")
				];
		};
		nix-serve = {
			enable = false;
			secretKeyFile = "/var/cache-priv-key.pem";
			bindAddress = "127.0.0.1";
			port = 5000;
		};
		nginx = {
			enable = true;
			recommendedProxySettings = true;
			recommendedTlsSettings = true;
			recommendedGzipSettings = true;
			recommendedOptimisation = true;
			statusPage = true;
			commonHttpConfig = ''
				charset utf-8;
				charset_types text/markdown text/plain text/xml text/css text/javascript application/javascript application/rss+xml;
			'';
			virtualHosts = {
				"kyletoft.se" = {
					forceSSL = true;
					enableACME = true;
					root = "/var/www/kyletoft.se";
				};
				"samuel.kyletoft.se" = {
					forceSSL = true;
					enableACME = true;
					default = true;
					root = "/var/www/samuel.kyletoft.se";
				};
				"www.samuel.kyletoft.se" = {
					forceSSL = true;
					enableACME = true;
					root = "/var/www/samuel.kyletoft.se";
				};
				"u3836.se" = {
					forceSSL = true;
					enableACME = true;
					root = "/var/www/u3836.se";
				};
				"marie.kyletoft.se" = {
					forceSSL = true;
					enableACME = true;
					root = "/var/www/marie.kyletoft.se";
				};
				"www.marie.kyletoft.se" = {
					enableACME = true;
					globalRedirect = "marie.kyletoft.se";
				};
				"dhack.u3836.se" = {
					forceSSL = true;
					enableACME = true;
					root = "/var/www/dhack.kyletoft.se";
				};
				"passwords.u3836.se" = {
					forceSSL = true;
					enableACME = true;
					root = "/var/www/secure-passwords";
				};
				"cflisp.u3836.se" = {
					forceSSL = true;
					enableACME = true;
					root = "/var/www/cflisp.kyletoft.se";
				};
				"termshare.u3836.se" = {
					addSSL = true;
					enableACME = true;
					locations."/".proxyPass = "http://127.0.0.1:12825";
				};
				"jellyfin.u3836.se" = {
					forceSSL = true;
					enableACME = true;
					locations."/".proxyPass = "http://127.0.0.1:8096";
				};
				"transmission.u3836.se" = {
					forceSSL = true;
					enableACME = true;
					root = "/var/www/u3836.se/transmission";
				};
				"hekate.u3836.se" = {
					forceSSL = true;
					enableACME = true;
					root = "/var/www/u3836.se/hekate";
				};
				"nix.u3836.se" = {
					addSSL = true;
					enableACME = true;
					locations."/".extraConfig = ''
						proxy_pass http://127.0.0.1:5000;
						proxy_set_header Host $host;
						proxy_set_header X-Real-IP $remote_addr;
						proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
					'';
				};
				"nuschka.u3836.se" = {
					forceSSL = true;
					enableACME = true;
					root = "/var/www/nuschka.u3836.se";
				};
				"static-test.u3836.se" = {
					addSSL = true;
					enableACME = true;
					root = "/var/www/test";
				};
				"status.u3836.se" = {
					addSSL = true;
					enableACME = true;
					root = "/var/www/status";
				};
				"dev.u3836.se" = {
					addSSL = true;
					enableACME = true;
					locations."/".proxyPass = "http://127.0.0.1:8080";
				};
				"ft.u3836.se" = {
					forceSSL = true;
					enableACME = true;
					locations."/".proxyPass = "http://127.0.0.1:8123";
				};
			};
		};
		openssh = {
			package = filcPkgs.openssh.override {
				withPAM = false;
				withLinuxMemlock = false;
			};
			settings.KbdInteractiveAuthentication = false;
		};
	};

	security = {
		acme = {
			acceptTerms = true;
			defaults.email = "samuel+acme@kyletoft.se";
		};
		doas.package = filcPkgs.doas.override {
			withPAM = false;
		};
	};

	system.stateVersion = "21.11";
}
