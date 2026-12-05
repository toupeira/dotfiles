#!/bin/bash

eval "$( dircolors -b )"

[ "$BASH_INTERACTIVE" ] || return

# dotfiles aliases
alias dt='dotfiles'
alias @='start'

# general shell aliases
alias ls='ls --color --quoting-style=literal'
alias ll='ls -lFh'
alias l='ls -A'
alias ..='cd ..'
alias ...='cd ../..'
alias ....='cd ../../..'
alias cd_='cd "$_"'
alias _='cd_'
alias back='cd "$OLDPWD"'
alias -- -='back'
alias cp='cp -v'
alias mv='mv -v'
alias rm='rm -vI'
alias du='du -ch'
alias df='df -h'
alias free='free -h'
alias ln='ln -snfvi'
alias mime='file -i'
alias killbg='kill -9 %1'
alias xcopy='xclip -selection clipboard -i'
alias xpaste='xclip -selection clipboard -o'
alias grep='grep -i --color=auto --exclude=.git'
alias egrep='grep -E'
alias fgrep='grep -F'
alias rgrep='grep -r'
alias ssh.direct='ssh -o ControlPath=none'
alias ssh.proxy='echo "Starting SOCKS proxy at socks5://localhost:8080"; ssh.direct -ND 8080'
alias ssh.syncthing='echo "Starting Syncthing proxy at http://localhost:9394"; ssh.direct -NL 9394:localhost:8384'
alias fd='fd --hidden'
alias mutt='neomutt'
alias ffmpeg='ffmpeg -hide_banner'
alias ffprobe='ffprobe -hide_banner'
alias colortest='colortest-python -np'
alias yt-dlp.cookies='yt-dlp --cookies-from-browser firefox'
alias cal='ncal'

# system administration
alias sctl='systemctl'
alias sctl.user='systemctl --user'
alias jctl='journalctl'
alias jctl.user='journalctl --user'
alias jctl.boots='journalctl --list-boots'
alias pstree='pstree -GUh'
alias ftrace='strace -fe trace=file'
alias ptrace='strace -fe trace=process'
alias psgrep='pgrep -fla'
alias pskill='pkill -fe'
alias smem='smem -akt'
alias watch='watch -cd -n 1 '
alias cpufreq='sudo watch "cpupower -c all frequency-info | grep assert"'
alias sleep-log='journalctl -u sleep.target --no-pager | grep ".*Stopped.*\|$"'
alias sleep-inhibit='systemd-inhibit sleep 999d'
alias btop='btop -p 1'
alias serve='simple-http-server --index --open --nocache --coop --coep'

# package management
alias pkget='aptitude -Z install'
alias pkgpurge='aptitude -Z purge'
alias pkgremove='aptitude -Z remove'
alias pkglist='dpkg -L'
alias pkgname='apt-cache pkgnames'
alias pkgsearch='apt-cache search'
alias pkgshow='command aptitude show'
alias pkginstall='sudo dpkg -i'

# development
alias vim='sensible-vim'
alias vi='vim'
alias vip='VIMCMD=vip sensible-vim'
alias vimdiff='vim -d'
alias nt='vi "+Neotree show current"'
alias vd.semicolon='vd --csv-delimiter=";"'

alias g='git'
alias e='git-edit'

alias o='obsidian'
alias n='obsidian --edit'
function notes {
  [ $# -gt 0 ] && n "$@" || cd ~/notes || return
}

alias ssh-keygen-secure='ssh-keygen -o -t ed25519'

# mux aliases
for command in bundle console dev edit log migrate run server test; do
  eval "alias @$command='mux @$command'"
done
unset command

# slack aliases
for dir in documents download images tmp scrapbook; do
  name=${dir:0:3}
  [ "$dir" = "images" ] && name="img"
  [ -d "/slack/$dir" ] && eval "alias $name='cd /slack/$dir'"
done
unset dir name

# sudo aliases

# expand aliases in arguments
alias sudo='sudo '

# vim
alias suvi='sudo TMUX=$TMUX $( which sensible-vim )'
alias sudiff='suvi -d'

# file management
alias sucp='sudo cp -i'
alias sumv='sudo mv -i'
alias surm='sudo rm -I'
alias suln='sudo ln'
alias suown='sudo chown -vR root:root'
alias sumod='sudo chmod -vR 644'

# debian tools
alias apt='sudo apt'
alias apt-get='sudo apt-get'
alias aptitude='sudo aptitude'
alias dpkg-reconfigure='sudo dpkg-reconfigure'
alias update-alternatives='sudo update-alternatives'

# system tools
alias modprobe='sudo modprobe'
alias rmmod='sudo rmmod'
alias ethtool='sudo ethtool'
alias nft='sudo nft'
alias tcpdump='sudo tcpdump'
alias lsop='sudo lsof -Pni | grep --color=never LISTEN | egrep --color=auto "^[^ ]+|:\w+"'
alias iotop='sudo iotop'

if getent passwd app >/dev/null; then
  alias su.app='sudo -u app'
  alias sctl.app='sudo -u app --preserve-env=SYSTEMD_LESS env XDG_RUNTIME_DIR=/run/user/1001 systemctl --user'
  alias jctl.app='journalctl _UID=$( id -u app )'
  alias podman.app='sudo -u app -D /home/app podman'
else
  alias jctl.snafu='ssh snafu journalctl'
fi
