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
