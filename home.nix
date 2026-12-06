{ config, pkgs, inputs, homeConfig, ... }:

let
	stablePkgs = import inputs.stablePkgs {};
	citraPkgs  = import inputs.citraPkgs {};
	vimPin     = import inputs.vimPin {};
	emacsPin   = import inputs.emacsPkgs { overlays = [
		inputs.emacsOverlay.overlays.default
		(_: p: {
			emacs-igc = p.emacs-igc.overrideAttrs(old: {
				preConfigure = ''
					export CC=${p.llvmPackages.clang}/bin/clang
					export CXX=${p.llvmPackages.clang}/bin/clang++
					export AR=${p.llvm}/bin/llvm-ar
					export NM=${p.llvm}/bin/llvm-nm
					export LD=${p.lld}/bin/ld.lld
					export RANLIB=${p.llvm}/bin/llvm-ranlib
				'';
				NIX_CFLAGS_COMPILE = toString (
					["-O2" "-flto=full"]
					++ homeConfig.nativeFlags
					++ old.NIX_CFLAGS_COMPILE or []
				);
			});
		})
	]; };
	system = pkgs.stdenv.hostPlatform.system;

	ispcGrammar = pkgs.tree-sitter.buildGrammar {
		language = "ispc";
		version  = "0.0.0+rev=ba1bb38";
		src = pkgs.fetchFromGitHub {
			owner = "tree-sitter-grammars";
			repo  = "tree-sitter-ispc";
			rev   = "ba1bb38ac8ddfa6aa7571cbfe9b4d029f7f77447";
			hash  = "sha256-biJ30aNRzfiuDdT0Xl4h8cQ7x84ck/no272+mjydne0=";
		};
	};

	# Pinned as ts-grammars are unstable and haskell-ts-mode is unmaintained.
	haskellGrammar = (pkgs.tree-sitter.buildGrammar {
		language = "haskell";
		version  = "0.23.2";
		src = pkgs.fetchFromGitHub {
			owner = "tree-sitter";
			repo  = "tree-sitter-haskell";
			rev   = "9b943b316db3cafc80c6d943a758d1f31fcbb772";
			hash  = "sha256-KDYpPxujAIwPZavMiyqLnxcLtgSQwYJ3Tw63Js5zB6Q=";
		};
	}).overrideAttrs (_: { name = "tree-sitter-haskell"; });

	haskell-ts-mode = (emacsPin.emacsPackages.haskell-ts-mode).overrideAttrs (_: {
		version = "1.3.5";
		src = pkgs.fetchurl {
			url    = "https://elpa.nongnu.org/nongnu/haskell-ts-mode-1.3.5.tar";
			sha256 = "19cy20wh2al1akgyx24jkks1hmfrhdrbw4h7a9g1nxsn7bw88lqy";
		};
	});

	gui = homeConfig.enableHyprland;
in {
	home = {
		username      = "u3836";
		homeDirectory = "/home/u3836";
		stateVersion  = "22.05";

		packages = let
			update-lorri = pkgs.writeShellScriptBin "update-lorri" (builtins.readFile scripts/update-lorri);
			hms          = pkgs.writeShellScriptBin "hms" "cd ~/dots/home ; home-manager switch --flake . --impure -L |& nom";
			hmb          = pkgs.writeShellScriptBin "hmb" "cd ~/dots/home ; home-manager build  --flake . --impure -L |& nom";
			doasedit     = pkgs.writeShellScriptBin "doasedit" (builtins.readFile scripts/doasedit);
			monitor      = pkgs.writeShellScriptBin "monitor" (builtins.readFile scripts/monitor);
			zellij-window = pkgs.writeShellScriptBin "zellij-window" (builtins.readFile scripts/zellij-window);
			mdpdf        = pkgs.writeShellScriptBin "mdpdf" ''
				export PATH=${pkgs.lib.strings.makeBinPath (with pkgs; [ tectonic pandoc ])}
				pandoc $1 -o $2 --pdf-engine=tectonic -s -V papersize:a4 --citeproc
			'';

		in with pkgs; [
			git
			jj
			wget
			eza
			fd
			tealdeer
			bat
			viu
			ripgrep
			fzf
			bottom
			htop
			dust
			ranger
			hyfetch
			trash-cli
			rsync
			xclip
			doasedit
			bluetui
			glow

			nil
			inputs.lsp-booster.packages.${system}.default
			bash-language-server
			shellcheck
			shfmt
			lua-language-server
			update-lorri
			hms
			hmb
			mdpdf
			zellij-window
		] ++

		(if gui then [
			libnotify

			monitor
			iptsd

			google-chrome

			vscode
			opencode
			rtk
			inputs.maki.packages.${system}.default
			pinta
			gimp

			(import inputs.curaPkgs {}).cura

			vesktop
			signal-desktop
			isync # Emacs email
			mu

			stablePkgs.libreoffice
			stablePkgs.hunspellDicts.sv_SE

			evince
			gnome-disk-utility
			megasync
			megacmd
			kdePackages.ark
			pcmanfm
			nautilus
			nautilus-open-any-terminal
			vlc
			mpv
			sgt-puzzles
			xournalpp
			prismlauncher
			eden
			dolphin-emu
			citraPkgs.yuzu
			fragments
			heroic
			mangohud
			ruffle
			mission-center
			scanmem # gameconqueror (cheatengine alternative)

			i2c-tools

			scrcpy

			virt-manager
			docker-compose
		] else []);

		sessionVariables = {
			EDITOR = "emacsclient -nw";
			XCURSOR_THEME = homeConfig.cursorTheme or "severa_cursors_linux_expanded";
			MOZ_ENABLE_WAYLAND = "1";
		};
	};

	programs = {
		git = {
			enable = true;
			signing.format = "openpgp"; # Keep old default for now
			settings = {
				user = {
					name  = "Samuel Kyletoft";
					email = "samuel@kyletoft.se";
				};
				core.editor    = "emacsclient -r";
				pull.ff        = "only";
				github.user    = "SKyletoft";
				safe.directory = "/etc/nixos/dots";
			};
		};

		neovim = {
			enable = true;
			withRuby = false;
			withPython3 = false;
			plugins = [(vimPin.vimUtils.buildVimPlugin {
				pname = "monokai_vim";
				version = "0.0.1";
				src  = vimPin.fetchFromGitHub {
					owner  = "SKyletoft";
					repo   = "monokai.nvim";
					rev    = "604186067ab1782361d251945c524eb622beb499";
					sha256 = "048blqrnm7rr4a0p0ffahfjzqf62hrcvpza7gmkc5jx2p0ca1k9k";
				};
			})];

			extraConfig = builtins.readFile ./neovim_init.vim;
			vimAlias = true;
		};

		emacs = {
			enable = true;
			package = emacsPin.emacs-igc.override {
				withGTK3 = false;
				withX    = gui;
				withWebP = gui;
			};
			extraPackages =
				epkgs: (with emacsPin.emacsPackages; [
					(epkgs.treesit-grammars.with-grammars (p:
						builtins.attrValues (builtins.removeAttrs
							(p // { tree-sitter-haskell = haskellGrammar; })
							[ "tree-sitter-cuda" ])))
					evil-textobj-tree-sitter

					emacsPin.python313Packages.python
					emacsPin.nodejs
					emacsPin.ispell

					direnv
					magit
					forge
					diff-hl
					evil
					doom-modeline
					ligature
					transpose-frame
					editorconfig
					ripgrep
					yasnippet
					yasnippet-snippets
					mixed-pitch
					corfu
					ivy
					ivy-posframe
					indent-bars

					buffer-terminator

					agent-shell

					pdf-tools
					inputs.ghostel.packages.${system}.default

					lsp-mode
					lsp-ui
					lsp-treemacs
					dape

					lsp-java
					nix-ts-mode
					haskell-ts-mode
					agda2-mode
					idris-mode
					merlin
					tuareg
					ocamlformat
					erlang
					lsp-haskell
					elsa
					flycheck # Todo: Replace flycheck-elsa with lsp when supported
					flycheck-elsa
					racket-mode
					wgsl-mode
					glsl-mode
					bnfc
					futhark-mode
					kotlin-mode
					pest-mode
					typescript-mode
					ein
					dyalog-mode
					roc-ts-mode
					typst-ts-mode
					swift-ts-mode
					qml-mode
					ponylang-mode
					ispc-mode
				]);
		};

		bash = {
			enable = true;

			shellAliases = {
				cat = "bat --paging=never --tabs=8";
				cd  = "z";
				ls  = "eza -a --icons --colour=always";
				ll  = "eza -la";
				lt  = "eza -a --tree";
				rm  = "trash-put";
				em  = "emacs -nw";
				vi  = "emacsclient -nw";
				neofetch = "neowofetch";
				restart-emacs = "pkill -9 emacs && emacs --daemon";
				".." = "cd ..";
			};

			shellOptions = [
				"histappend"
				"checkwinsize"
				"globstar"
			];

			initExtra = builtins.readFile ./bashrc;
		};

		hstr = {
			enable = true;
			enableBashIntegration = true;
		};

		direnv = {
			enable = true;
			silent = true;
		};

		zoxide = {
			enable                = true;
			enableBashIntegration = true;
		};

		firefox = {
			enable = gui;
			languagePacks = [ "en-GB" "sv" ];
			configPath = ".mozilla/firefox"; # Silence changed default
			profiles.default = {
				id = 0;
				name = "default";
				isDefault = true;
				settings = {
					browser = {
						newtabpage.enabled = false;
						startup.homepage = "chrome://browser/content/blanktab.html";
						toolbars.bookmarks.visibility = "always";
						translations.neverTranslateLanguages = "sv";
						ai.control = {
							default = "blocked";
							linkPreviewKeyPoints = "blocked";
							pdfjsAltText = "blocked";
							sidebarChatbot = "blocked";
							smartTabGroups = "blocked";
							translations = "blocked";
						};
						extensions = {
							autoDisableScopes = 0;
							enabledScopes = 15;
							update = {
								autoUpdateDefault = false;
								enabled = false;
							};
						};
					};
					general.autoScroll = true;
				};
				search = {
					force = true;
					default = "ddg";
					order = [ "ddg" "wikipedia" ];
					engines = {
						"wikipedia".metaData.alias = "@wiki";
						"google".metaData.hidden = true;
						"amazondotcom-us".metaData.hidden = true;
						"bing".metaData.hidden = true;
						"ebay".metaData.hidden = true;
					};
				};

				extensions.packages = with pkgs.nur.repos.rycee.firefox-addons; [
					bitwarden
					ublock-origin
					privacy-badger
					vimium
					sponsorblock
					consent-o-matic
					enhanced-h264ify
					video-downloadhelper
					old-reddit-redirect
					reddit-enhancement-suite
					british-english-dictionary-2
					swedish-dictionary
				];
			};
		};

		ghostty = {
			enable = true;
			enableBashIntegration = true;
		};

		zellij.enable = true;
	};

	services = {
		lorri = {
			enable = true;
			enableNotifications = true;
		};

		tldr-update = {
			enable = true;
			package = pkgs.tealdeer;
		};
	};

	xdg = {
		mimeApps.defaultApplications = {
			"http" = [ "firefox.desktop" ];
			"https" = [ "firefox.desktop" ];
		};
		configFile = {
			"ghostty/config".source           = ./ghostty;
			"rustfmt/rustfmt.toml".source     = ./rustfmt.toml;
			"hypr/hyprpaper.conf".source      = ./hyprpaper.conf;
			"swaylock/config".source          = ./swaylock;
			"fourmolu.yaml".source            = ./fourmolu.yaml;

			"emacs".source =
				config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/dots/emacs";
			"quickshell".source =
				config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/dots/quickshell";
			"hypr/hyprland.lua".source =
				config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/dots/hyprland.lua";
			"zellij/config.kdl".source =
				config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/dots/zellij.kdl";
			"illogical-impulse/config.json".source =
				config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/dots/illogical-impulse.json";

			"maki/init.lua".source =
				config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/dots/maki.lua";
			"maki/lua/fm".source =
				config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/dots/maki/fm";
			"maki/plugin.toml".source =
				config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/dots/maki/fm/plugin.toml";
		};
	};

	home.file = {
		# Files
		".gdbinit".source              = ./gdbinit;
		".nanorc".source               = ./nanorc;
		".clang-format".source         = ./clang-format;
		".compile_commands.txt".source = ./clangd_config;
		".ghci".source                 = ./ghci;
		".vimrc".source                = ./vimrc;
		".cargo/config.toml".text      =
''[target.x86_64-unknown-linux-gnu]
linker = "${pkgs.clang}/bin/clang"
rustflags = ["-C", "link-arg=-fuse-ld=${pkgs.mold}/bin/mold", "-C", "target-cpu=native"]
'';

		# Treesitter grammars (installed into the out-of-store emacs tree)
		"dots/emacs/tree-sitter/libtree-sitter-roc.so".source =
			"${inputs.roc-ts.packages.${system}.default}/parser";
		"dots/emacs/tree-sitter/libtree-sitter-swift.so".source =
			"${inputs.swift-ts.defaultPackage.${system}}/parser";
		"dots/emacs/tree-sitter/libtree-sitter-ispc.so".source =
			"${ispcGrammar}/parser";

		# Extra desktop files
		".local/share/applications/signal-background.desktop".source = ./signal-background.desktop;
		".local/share/applications/emacs.desktop".source             = ./emacsclient.desktop;

		# Emacs
		"dots/emacs/configs/dictionary-path.el".text = ''
;; -*- lexical-binding: t -*-

(setq ispell-program-name "${emacsPin.hunspell}/bin/hunspell")
(setenv "DICPATH" (concat
	"${emacsPin.hunspellDicts.en_GB-ise}/share/hunspell"
	":"
	"${emacsPin.hunspellDicts.sv_SE}/share/hunspell"))
(provide 'dictionary-path)
'';
	};

	# Let Home Manager install and manage itself.
	programs.home-manager.enable = true;
}
