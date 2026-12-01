# Setting up Ubuntu

Notes from setting up the main Ubuntu box (24.04 LTS, noble), so another
machine can be set up roughly the same way. Run the steps in order. Each
section is independent, so you can skip any you don't need.

## 1. Base packages

```bash
sudo apt update && sudo apt upgrade -y
sudo apt install -y build-essential curl git gitk tmux htop hunspell wbritish \
    openssh-server fail2ban gnome-tweaks imagemagick rclone
```

Python 3.15 comes from the deadsnakes PPA:

```bash
sudo add-apt-repository ppa:deadsnakes/ppa
sudo apt update
sudo apt install -y python3.15 python3.15-dev python3.15-venv
python3.15 -m ensurepip --user      # gives ~/.local/bin/pip3.15
```

## 2. Dotfiles

```bash
mkdir -p ~/src && cd ~/src
git clone git@github.com:jkfurtney/dotfiles.git   # or the https URL before ssh keys are set up
ln -sf ~/src/dotfiles/.inputrc ~/.inputrc        # turns off the terminal bell
bash ~/src/dotfiles/git_setup.sh                 # git name/email/colors
```

Don't symlink the repo `.bashrc` on Linux. It's the Windows/git-bash one, with
conda paths. Instead, keep Ubuntu's default `~/.bashrc` and add these lines at
the bottom:

```bash
alias gs='git status'
alias gk='gitk --all'
set -o ignoreeof
alias rm='rm -i'
alias mv='mv -i'
alias python="python3.15"
PATH=.:~/bin/:~/.local/bin/:$PATH
alias pi='ipython -i'
alias pip="pip3"
```

## 3. Color terminal when logging in over ssh

**Problem:** over ssh the prompt had no colors and none of the aliases worked.

**Cause:** an ssh session starts a *login* shell. A login shell reads the first
file it finds out of `~/.bash_profile`, `~/.bash_login` and `~/.profile`. Some
installer (the EB CLI) had created `~/.bash_profile`, so `~/.profile` stopped
being read. `~/.profile` is the file that sources `~/.bashrc`, and `~/.bashrc`
is where the color prompt and aliases are set.

**Fix:** have `~/.bash_profile` hand off to `~/.profile` at the top:

```bash
# ~/.bash_profile
# Login shells (e.g. ssh) read this instead of ~/.profile; chain to it so ~/.bashrc gets loaded.
[ -f "$HOME/.profile" ] && . "$HOME/.profile"

# ...anything an installer added goes below...
```

If there's no `~/.bash_profile` at all, you don't need to do anything. Also
make sure `$TERM` is something like `xterm-256color`. The default `.bashrc`
only turns on the color prompt for `xterm-color` or `*-256color`.

## 4. Caps Lock as Control

GNOME (Wayland or X11), per user:

```bash
gsettings set org.gnome.desktop.input-sources xkb-options "['caps:ctrl_modifier']"
```

Or use GNOME Tweaks → Keyboard → Additional Layout Options → Caps Lock behavior →
"Caps Lock is also a Ctrl".

To make it apply system-wide, including the text console and the login screen,
edit `/etc/default/keyboard`:

```
XKBOPTIONS="ctrl:nocaps"
```

then run `sudo dpkg-reconfigure -f noninteractive keyboard-configuration` (or reboot).

(The `win_caps_ctrl.reg` file in this repo does the same thing on Windows.)

## 5. SSH server (key-only login)

`openssh-server` was installed in step 1. Enable it:

```bash
sudo systemctl enable --now ssh
```

**Before turning off password login,** copy your public key over from the
machine you'll connect from, and check that key login works:

```bash
# on the client
ssh-copy-id jkf@<new-host>
ssh jkf@<new-host>        # should not ask for a password
```

Then lock it down with `/etc/ssh/sshd_config.d/00-keys-only.conf`:

```
PasswordAuthentication no
KbdInteractiveAuthentication no
PermitRootLogin no
PubkeyAuthentication yes
AllowUsers jkf
```

```bash
sudo sshd -t && sudo systemctl restart ssh   # -t checks the config before restarting
```

Keep your current session open and test from a second terminal before you log out.

### fail2ban

Bans IPs that keep failing ssh logins. On 24.04,
`/etc/fail2ban/jail.d/defaults-debian.conf` should look like:

```
[DEFAULT]
banaction = nftables
banaction_allports = nftables[type=allports]
backend = systemd

[sshd]
enabled = true
```

```bash
sudo systemctl enable --now fail2ban
sudo fail2ban-client status sshd
```

### Client side

There's an `ssh_config` in this repo that can be copied to `~/.ssh/config`.
Generate a key on the new machine if needed (`ssh-keygen -t ed25519`), then add
the `.pub` to GitHub (`gh ssh-key add ~/.ssh/id_ed25519.pub`).

## 6. GitHub CLI (gh)

```bash
sudo apt install -y gh
gh auth login            # choose GitHub.com, SSH, log in with a browser
gh auth setup-git
```

(Ubuntu's `gh` is older. If you need a newer one, use GitHub's apt repo:
https://github.com/cli/cli/blob/trunk/docs/install_linux.md)

## 7. AWS CLI

On this box it's AWS CLI v1, installed with pip into the user site for python3.15:

```bash
python3.15 -m pip install --user awscli
aws --version            # aws-cli/1.x ... Python/3.15
aws configure            # access key, secret, default region, output format
```

Or, for AWS CLI v2 (the official installer, independent of the system Python):

```bash
curl "https://awscli.amazonaws.com/awscli-exe-linux-x86_64.zip" -o awscliv2.zip
unzip awscliv2.zip && sudo ./aws/install
```

Copying `~/.aws/` from the old machine is quicker than re-running `aws configure`,
but it contains secrets, so use `scp` and don't put it in this repo.

## 8. Claude Code

Native installer. It puts `claude` in `~/.local/bin`, which step 2 already adds to `PATH`:

```bash
curl -fsSL https://claude.ai/install.sh | bash
claude --version
claude                   # first run asks you to log in
```

Global instructions go in `~/.claude/CLAUDE.md`. Mine currently says:

```
on this machine please use python3.15
prompt me about installing software (including pip install)

the awscli and gh cli are installed and authenticated on this machine.
```

## 9. Optional extras

These are on this box but aren't needed for the basic setup:

- **Emacs**: `sudo snap install emacs --classic`, then point `~/.emacs` at this repo's `.emacs`.
- **Docker**: Docker's apt repo, `docker-ce docker-ce-cli containerd.io docker-buildx-plugin docker-compose-plugin`.
- **Google Chrome, Dropbox**: their `.deb`s (each one adds its own apt source).
- **NVIDIA**: `sudo ubuntu-drivers install`.

## Checklist

- [ ] apt packages + python3.15
- [ ] dotfiles cloned, `.inputrc` linked, git configured
- [ ] `~/.bashrc` additions; `~/.bash_profile` sources `~/.profile`
- [ ] Caps Lock → Ctrl
- [ ] sshd enabled, key copied, passwords disabled, fail2ban running
- [ ] `gh auth login`
- [ ] `aws configure`
- [ ] Claude Code installed and logged in
