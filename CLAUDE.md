# dotfiles

Personal dotfiles: shell configs (`.bashrc`, `.zshrc`, `bashrc_windows`),
Emacs (`.emacs` + supporting `.el` files), assorted scripts (`.py`, `.ahk`,
`.sh`), and small standalone Emacs Lisp packages (`npy-view.el`,
`doctest-mode.el`, `blacken.el`, etc). Used across Linux, macOS, and
Windows machines from the same checkout.

## .emacs

Single monolithic init file (`~/src/dotfiles/.emacs` on Linux/macOS,
`c:/src/dotfiles/.emacs` on Windows). Platform branching is done at the top
via `jkf/windows-p` (checks `system-type`) and, further down, a
`(pcase system-name ...)` block for per-machine tweaks (frame size, fonts,
etc). Most custom functions/variables are prefixed `jkf/`.

Packages are managed with plain `package.el`: the `my-packages` list
(~line 103) is installed via `package-install-selected-packages` near the
top of the file, before most other configuration runs. Anything that needs
to exist on `exec-path`/`PATH` *before* that call (e.g. a compiler needed to
build a package's native module) has to be set up earlier still, in the
`jkf/windows-p` branch near the top of the file (~line 86), not in the
later "windows specific setup" block (~line 441) where most other Windows
PATH additions live — that block runs too late for anything package
installation depends on.

### Spell checking setup

**jinx** is the only spell-checker now — auto-enabled via `text-mode-hook`,
`rst-mode-hook`, `org-mode-hook`, `python-mode-hook`. It binds directly to
libenchant's C API via a compiled dynamic module, so there's no subprocess
or per-check IPC and no startup stall.

flyspell + hunspell/ispell.el were kept installed as a fallback for a
while after jinx became the default (flyspell/ispell.el drive hunspell as
a long-lived subprocess over a pipe, whose first spawn — parsing the
affix/dictionary files — used to stall Emacs on first use). That fallback,
along with its `C-c s j`/`C-c s f` toggle (`jkf/spell-checker-jinx`/
`jkf/spell-checker-flyspell`) and all `ispell-program-name`/hunspell setup
in `.emacs`, has since been removed entirely — nothing depended on it and
jinx has been reliable on its own.

**Windows-specific build chain for jinx** (this is the part with sharp
edges — worth reading before touching it again):

jinx compiles its own native module (`jinx-mod.c` → `jinx-mod.dll`) the
first time `jinx-mode` runs, by shelling out to a C compiler and
`pkg-config --cflags --libs enchant-2`. None of that ships with Windows or
with Emacs, so the machine needed:

- **MSYS2** installed at `C:\msys64`.
- The `mingw-w64-x86_64-{gcc,pkgconf,enchant,hunspell,hunspell-en}`
  packages, all from MSYS2's `mingw64` repo — deliberately *not* mixed
  with the unrelated MinGW-w64 gcc that ships with Strawberry Perl
  (`C:\Strawberry\c\bin\gcc.exe`), to avoid linking a compiler and a
  libenchant build from two different toolchains against each other.
- `C:\msys64\mingw64\bin` added to `exec-path`/`PATH` early in `.emacs`
  (before package installation) — this is what lets jinx's `call-process`
  find `gcc`/`pkg-config` to *compile* the module.
- `C:\msys64\mingw64\bin` **also** added to the Windows **user-level PATH
  environment variable** (outside Emacs — via registry/`setx`, not
  `setenv` in `.emacs`). This is the non-obvious part: the compiled
  `jinx-mod.dll` is loaded with `module-load`, which does a Windows
  `LoadLibrary` that needs `libenchant-2-2.dll` on the **process's PATH at
  the moment Emacs started**. Setting `PATH` from inside `.emacs` via
  `setenv` is too late for this — it was tested directly and confirmed to
  fail; only a PATH set before the Emacs process launches works. Concretely:
  **after any change to this PATH entry, Emacs must be fully restarted**
  (a running Emacs, or one launched from an already-running shell that
  predates the change, won't pick it up).

**Known-benign warning**: enchant's `nuspell` provider plugin
(`enchant_nuspell.dll`) fails to load with a "specified procedure could
not be found" warning on this setup. Harmless — enchant falls back to the
`hunspell` provider (from `mingw-w64-x86_64-hunspell` +
`mingw-w64-x86_64-hunspell-en`), which is what's actually used and works
correctly for `en_US`.

**Gotchas hit during first install** (both one-time, both resolved):

- `package-install jinx` can fail with `...tar: Not found` if the local
  MELPA archive index is stale — MELPA only keeps the latest build of a
  package, so an old cached `archive-contents` can point at a filename
  that's since been pruned. Fix: `M-x package-refresh-contents` before
  retrying the install.
- The very first native-module compile can fail inside Emacs
  (`*jinx module compilation*` buffer shows the `gcc` command and
  "Compilation ... failed" with *no* compiler diagnostics at all — exit
  code nonzero, zero output). Running the exact same `gcc` command by hand
  in the package's ELPA directory succeeded immediately and produced a
  working `jinx-mod.dll` — this looked like a one-off (possibly
  antivirus/Defender scanning a freshly-written, unsigned `.dll` on first
  sight). Since jinx only recompiles when `jinx-mod.dll` is missing,
  building it once by hand is enough to unblock `jinx-mode` for good.

The `en_US` dictionary jinx uses comes from MSYS2's
`mingw-w64-x86_64-hunspell-en` package (installed into
`C:\msys64\mingw64\share\hunspell`), which enchant's hunspell provider
finds on its own. Nothing in `.emacs` points at a local dictionary.

A copy of the LibreOffice English dictionaries (`dict-en-20260101/` and
`dict-en-20260101.zip`) may be sitting in the checkout. It's gitignored and
not needed. If you ever want it, e.g. as a fallback when MSYS2's
`hunspell-en` isn't available, get it from
https://extensions.libreoffice.org/en/extensions/show/english-dictionaries
or https://github.com/LibreOffice/dictionaries (`en/` directory).

## Monitor input switching (DDC/CI)

The desk monitor is a **Dell S3225QS** shared between the Windows PC
(**HDMI1**, VCP input value `0x11`) and a Mac Studio (**HDMI2**, `0x12`).
Inputs are switched over DDC/CI, VCP code `0x60`. The Dell reports the
current input as `0x1111` (the code repeated in both bytes), so compare only
the low byte.

- **Windows side (done):** `monitor_input.ahk` (AutoHotkey v1, calls
  `dxva2.dll` directly, no extra tools needed). Ctrl+Alt+M toggles,
  Ctrl+Alt+1 = HDMI1, Ctrl+Alt+2 = HDMI2. Reading the input was tested;
  `0x12` for HDMI2 was assumed from Dell convention and not yet confirmed.
- **Mac side (TODO, for a session on the Mac Studio):** add a matching
  hotkey so the Mac can switch the monitor back to the PC. Once the monitor
  shows the Mac, the PC usually can't reach it over DDC, so this is the
  reliable way back. Plan: `brew install m1ddc`, then `m1ddc set input 17`
  (17 = `0x11` = HDMI1, the PC) and `m1ddc get input` to check, bound to a
  hotkey (Hammerspoon, or a Shortcuts "Run Shell Script" action with a
  keyboard shortcut). BetterDisplay is a GUI alternative. Matching the
  Windows bindings (Ctrl+Alt+1 / Ctrl+Alt+2, toggle on Ctrl+Alt+M) would be
  nice. When it's done, confirm the real HDMI2 value and update this section.

## clam setup

`clam` is a **MacBook9,1** (12-inch 2016 MacBook) running **Xubuntu 26.04**
(**XFCE 4.20**, **X11** session — not Wayland, not GNOME). All desktop
tweaks below are XFCE-specific (`xfconf-query` / `setxkbmap`), not GNOME
`gsettings`.

### Caps Lock → Control

- Live, no sudo: `setxkbmap -option ctrl:nocaps`.
- Persistent: `XKBOPTIONS="ctrl:nocaps"` in `/etc/default/keyboard`
  (applied at every X session start; survives reboot and login manager).

### Command key = Super

On the Apple keyboard under Linux, **Command reports as `Super_L`/`Super_R`**
(confirmed via `xmodmap -pm`: both sit on `mod4`). So every "Command-X"
goal below is really a Super-X binding in the `xfce4-keyboard-shortcuts`
xfconf channel. Option = Alt (`mod1`).

### Command+Tab → cycle all windows

- `/xfwm4/custom/<Super>Tab` = `cycle_windows_key` (full Alt-Tab-style
  cycling through *all* windows; the Xubuntu default was
  `switch_window_key`, which only cycles windows of the *same* app).
- `/xfwm4/custom/<Super><Shift>Tab` = `cycle_reverse_windows_key` (reverse),
  mirroring the stock `<Alt>Tab` / `<Alt><Shift>Tab` pair.

**Two sharp edges hit while setting this up (both important):**

1. **`setxkbmap` stales xfwm4's key grabs.** Running `setxkbmap -option
   ctrl:nocaps` rewrites the modifier map, which invalidated xfwm4's
   existing passive grabs — **Alt+Tab stopped working** until xfwm4
   re-grabbed. xfwm4 4.20 has no `--reload` flag. Two ways to force a
   re-grab without logging out: **log out/in**, or **nudge the binding**
   (write a different value to the shortcut property and then write the
   wanted value back — xfwm4 re-reads the channel on change and re-grabs).
   A full logout also works and is the clean reset.

2. **The bare `Super_L`→Whisker binding shadows `Super+Tab`.** Xubuntu
   binds `Super_L`/`Super_R` directly to `xfce4-popup-whiskermenu` under
   `/commands/custom/` — which makes **xfsettingsd grab the Super key**,
   so `Super+Tab` never reaches xfwm4 (while Alt+Tab, and xfsettingsd's own
   `Super+e` etc., still work). Logging out does **not** fix this — the
   binding re-grabs Super on every login. Fix: remove the bare bindings and
   restore tap-to-open with **xcape** (see next).

### Command alone → Whisker menu (xcape)

Because the bare `Super_L` grab has to go (above), tap-to-open is restored
with `xcape`, which turns a modifier *tap* into a keypress while leaving the
*held* modifier free as a modifier for `Super+Tab`:

- Removed `/commands/custom/Super_L` and `/commands/custom/Super_R` (the
  inactive `/commands/default/` keytheme still lists them — that profile
  isn't active, leave it).
- Whisker is bound to a neutral combo, **`Ctrl+Escape`**
  (`/commands/custom/<Primary>Escape` → `xfce4-popup-whiskermenu`; this was
  already a stock default). Note Ctrl = Caps Lock now, so **Caps+Escape**
  also opens it.
- `sudo apt install -y xcape`, then run
  `xcape -e 'Super_L=Control_L|Escape'` — a quick *tap* of Command fires
  Ctrl+Esc (opens Whisker); *holding* Command is a plain Super modifier, so
  `Super+Tab` works. It runs at every login via
  `~/.config/autostart/xcape.desktop` (`Exec=xcape -e
  Super_L=Control_L|Escape`); launch it by hand once for the current session.
- **Order matters.** Freeing the Super key (removing the bare bindings) was
  *not* enough on its own: `Super+Tab` still didn't fire because xfwm4's grab
  for it was also stale (gotcha 1). It only started working after the bare
  `Super_L` grab was gone *and* the `<Super>Tab` binding was re-nudged so
  xfwm4 re-grabbed it with Super now unobstructed. All three
  (Command+Tab, Command+Shift+Tab, tap-Command→Whisker) are confirmed
  working.

### Window tiling (xfwm4)

xfwm4's built-in tiling is used — no extra tiling WM. Half-screen tiling is
bound to **Command+arrow** (`<Super>Left`/`Right`/`Up`/`Down` →
`tile_left_key` etc.; `Up`/`Down` toggle maximize at the extremes). Quarters
are bound to the numeric keypad (`<Super>KP_7`/`KP_9`/`KP_1`/`KP_3`), which
this 12″ MacBook lacks a physical keypad for — so from the keyboard only the
halves are reachable; corners are also reachable by dragging a window into a
screen corner (`tile_on_move` is on). Dragging to a side edge tiles that
half, dragging to the top maximizes.

**Stale-grab gotcha (same root cause as gotcha 1 above).** The
`setxkbmap -option ctrl:nocaps` that `/etc/default/keyboard` applies at X
session start rewrites the modifier map and invalidates xfwm4's passive key
grabs. The symptom seen here: `Command+Left` tiled left but `Command+Right`
did nothing — identical bindings in the `xfce4-keyboard-shortcuts` channel,
but one grab had gone stale. Fix is the usual nudge: write a throwaway value
to the shortcut property and then the real one back, so xfwm4 re-reads the
channel and re-grabs:

```sh
P='/xfwm4/custom/<Super>Right'
xfconf-query -c xfce4-keyboard-shortcuts -p "$P" -s tile_right_key_tmp
xfconf-query -c xfce4-keyboard-shortcuts -p "$P" -s tile_right_key
```

Made durable with **`clam-xfwm-tile-regrab.sh`** (in this repo), which
nudges all four `<Super>`+arrow bindings. It runs at every login via
`~/.config/autostart/clam-xfwm-tile-regrab.desktop` (that `.desktop` lives on
the machine, not in the repo — same arrangement as `xcape.desktop`). The
script `sleep 3`s first so it runs *after* setxkbmap and xfwm4's own startup
grabs have settled. Launch it by hand (`./clam-xfwm-tile-regrab.sh`) to fix a
running session without logging out.

### SSH into clam

- Only the ssh *client* ships; the server was installed:
  `sudo apt install -y openssh-server`, then
  `sudo systemctl enable --now ssh`.
- Reach it at `ssh jkf@clam` or `ssh jkf@192.168.4.173` (wifi `wlp2s0`; the
  DHCP address can change — check with `ip -4 addr`). If `ufw` is ever
  enabled, `sudo ufw allow ssh`.
- **Key-only auth** is enforced via a drop-in,
  `/etc/ssh/sshd_config.d/99-hardening.conf` (`PasswordAuthentication no`,
  `PubkeyAuthentication yes`, `KbdInteractiveAuthentication no`,
  `PermitRootLogin no`). Authorized keys live in `~/.ssh/authorized_keys`;
  add one from a machine that can already get in with `ssh-copy-id jkf@clam`.
  Always confirm `ssh -o PasswordAuthentication=no jkf@clam` works *before*
  disabling passwords. To revert: `sudo rm
  /etc/ssh/sshd_config.d/99-hardening.conf && sudo systemctl restart ssh`
  (the local console is the fallback if ever locked out).

## Remote sessions on Luigi (ssh, shpool, WezTerm)

**Luigi** is the Ubuntu 24.04 box (36 cores, user `jkf`) used over ssh from
the Windows PC. Two ssh aliases in `~/.ssh/config` on the PC:

- `home-lan`: Luigi's LAN address, port 22. Use this at home; it goes
  straight across the LAN.
- `home`: a dynamic-DNS name and a port forwarded by the router. Works from
  anywhere. On the home LAN it bounces through the router's public address
  (hairpin NAT), about 10x slower than `home-lan`.

(This repo is public: keep the real hostname, port and addresses in
`~/.ssh/config` only, not here.)

### ssh keys: use Windows' OpenSSH, not Git's

The key (`~/.ssh/id_ed25519`) is loaded in the **Windows ssh-agent**
service. Only Windows' own OpenSSH (`C:\Windows\System32\OpenSSH\ssh.exe`)
can use that agent. Git's ssh (`C:\Program Files\Git\usr\bin\ssh.exe`),
which comes first on PATH in Git Bash, can't, and so asks for the
passphrase (or fails with "Permission denied (publickey)" in batch mode).

- git is set to Windows' ssh via `git config --global core.sshCommand
  C:/Windows/System32/OpenSSH/ssh.exe`.
- `~/.bashrc` on the PC (not the `bashrc_windows` in this repo, which is
  stale and not sourced) aliases `ssh`, `scp` and `ssh-add` to the Windows
  versions, except when `$TERM_PROGRAM` is `mintty`: Windows console
  programs misbehave in the classic Git Bash window, so there Git's ssh is
  kept (and asks for the passphrase).
- Claude Code automation: call `C:\Windows\System32\OpenSSH\ssh.exe -o
  BatchMode=yes home-lan ...` explicitly. Pipe multi-line scripts with
  `ssh.exe home 'bash -s' <<'EOF'` from Bash; PowerShell quoting mangles
  them. Luigi has no passwordless sudo, so ask the user to run sudo steps.

### Why not tmux: Claude Code lags inside it

Claude Code was sluggish over ssh inside tmux but fine in a plain ssh
session (network, Luigi's load and CrowdStrike on the PC were all ruled
out). Upgrading tmux from Ubuntu's 3.4 to 3.8a (built from source into
`~/.local` on Luigi) and the settings in `.tmux.conf` here (24-bit color,
synchronized output) helped some but not enough. tmux keeps its own copy of
the screen and redraws it, which Claude Code's fullscreen renderer suffers
from. `escape-time 0` additionally made trackpad scrolling print mouse codes
(`[<65;40;12M`) over slow links, hence 50 ms.

`.tmux.conf` here is a copy of `~/.tmux.conf` on Luigi.

### shpool: persistent sessions without the redraw layer

[shpool](https://github.com/shell-pool/shpool) keeps shells alive across
disconnects but passes output straight through, so Claude Code is as fast
as plain ssh and the terminal's own scrollback works. On Luigi:

- Binary: `~/.local/bin/shpool` (0.11.8, prebuilt release from GitHub; no
  Rust toolchain needed). No config file; defaults are fine.
- Systemd user units in `~/.config/systemd/user/shpool.{service,socket}`,
  from the repo's `systemd/` folder with `ExecStart` changed to
  `%h/.local/bin/shpool daemon`. The socket is enabled and starts the
  daemon on first use.
- **Linger is on** (`loginctl enable-linger jkf`), so sessions survive
  logging out. Without it systemd kills the user's services, shpool and
  every session in it, when the last ssh connection closes.

Usage:

    shpool attach main        # create or reattach the session "main"
    # detach: Ctrl+Space then Ctrl+Q (or close the tab / lose the connection)
    shpool attach -f main     # take over a session still attached elsewhere
    shpool list               # sessions and whether each is attached
    shpool kill main          # end it

**Clam** (the Xubuntu MacBook, see "clam setup" above) has the same shpool
setup: binary, user units and linger. ssh aliases on the PC: `clam` (LAN
only) and `clam-away` (`ProxyJump home`, works from anywhere; Clam accepts
the PC's key directly). Luigi also has its own `clam` alias and key.

From the PC in one step: `ssh -t home-lan '~/.local/bin/shpool attach
main'` (full path because a command passed to ssh doesn't load
`~/.profile`, so `~/.local/bin` isn't on PATH). After reattaching to
Claude, Ctrl+L or a window resize makes it redraw.

### WezTerm on the PC

`.wezterm.lua` here is a copy of `~/.wezterm.lua` on the PC (WezTerm
installed with `winget install wez.wezterm`). It:

- opens Git Bash (`C:\Program Files\Git\bin\bash.exe --login -i`) by default;
- binds **Alt+L** to a launcher (also right-click the `+` tab button) with
  entries for Luigi via `home-lan` or `home`, each going straight into
  `shpool attach main` using Windows' ssh, the same for Clam via `clam` or
  `clam-away`, plus a plain Luigi shell, Git Bash and PowerShell.

Why WezTerm over Windows Terminal: it can run Git Bash as the default shell
with tabs and splits, and its config is in a text file kept here. Claude
Code was fine in both once tmux was out of the way.
