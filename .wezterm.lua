-- WezTerm config: Git Bash by default, plus quick entries for Luigi.
local wezterm = require 'wezterm'
local act = wezterm.action
local config = wezterm.config_builder()

-- Git for Windows' bash (bin\bash.exe sets up Git's PATH; --login reads ~/.bash_profile)
local git_bash = { 'C:/Program Files/Git/bin/bash.exe', '--login', '-i' }

-- Windows' own ssh can use the key loaded in the Windows ssh-agent (Git's ssh can't)
local win_ssh = 'C:/Windows/System32/OpenSSH/ssh.exe'

config.default_prog = git_bash
config.scrollback_lines = 20000

-- Launcher: Alt+L, or right-click the + tab button
config.launch_menu = {
  { label = 'Git Bash', args = git_bash },
  { label = 'Luigi (home LAN, shpool main)', args = { win_ssh, '-t', 'home-lan', '~/.local/bin/shpool attach main' } },
  { label = 'Luigi (away, shpool main)', args = { win_ssh, '-t', 'home', '~/.local/bin/shpool attach main' } },
  { label = 'Luigi (home LAN, plain shell)', args = { win_ssh, 'home-lan' } },
  { label = 'Clam (home LAN, shpool main)', args = { win_ssh, '-t', 'clam', '~/.local/bin/shpool attach main' } },
  { label = 'Clam (away via Luigi, shpool main)', args = { win_ssh, '-t', 'clam-away', '~/.local/bin/shpool attach main' } },
  { label = 'PowerShell', args = { 'powershell.exe', '-NoLogo' } },
}

config.keys = {
  { key = 'l', mods = 'ALT', action = act.ShowLauncherArgs { flags = 'LAUNCH_MENU_ITEMS' } },
}

return config
