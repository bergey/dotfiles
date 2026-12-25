# -*- mode: sh; -*-

# https://unix.stackexchange.com/questions/616676/set-net-wm-name-to-the-currently-running-command-in-linux
# also has a bash hook to name based on current command
alias namewin="printf '\033]2;%s\033\\'"

alias duh='du -shc *'
alias largest='du -shc * | sort -h'

if [ "$(uname)" = "Darwin" ]; then
    alias emacs='open ~/.nix-profile/Applications/Emacs.app --args'
elif [ -d /etc/nixos ]; then
    alias install='nix-env -i'
    alias up='sudo nixos-rebuild switch --upgrade'
else
    alias install='sudo aptitude install'
    alias up='apt update; apt upgrade -y'
    alias apt='sudo aptitude'
fi

# xrandr commands
alias xr2="xrandr --output HDMI-1 --left-of eDP-1 --mode 1920x1080"
alias xr1="xrandr --output HDMI-1 --off"

# emacs
alias edit='emacsclient -nw'
alias save='emacsclient -e "(save-some-buffers t)"'

# networking
alias wscan='nmcli dev wifi list'
alias wup='nmcli conn up'
alias pong='ping google.com'

# maybe a better version: https://github.com/commercialhaskell/stack/issues/1843
alias 'stack-all-dependencies'="stack ls dependencies | sed 's/ /-/' | grep  \"$(pwd)\|rts\" -v | xargs stack unpack"
alias 'stack-build=stack build --test --no-run-tests'

# git
alias forcepush='git push --force-with-lease'
alias git_fast='git commit -a --amend --no-edit'
alias shortlog='git log --pretty=format:"%ai %s"'
# report directories (and files, uselessly) in the current dir not registered with mr
# only works if .mrconfig is in this dir, not a parent directory
alias mrdiff='diff <(ls) <(sed -nE "s/\[(.*)\]/\1/p" .mrconfig | sort)'

# jj https://github.com/jj-vcs/jj
alias jj_push_trunk='jj bookmark move trunk --to @- && jj git push'
alias jbap='jj b a && jj push' # same as above, using some jj subcommand aliases

# 'system' utils
alias serve='python3 -m http.server'

alias screenshot='import -window root $(date +%F)-screenshot.jpg'
alias lock='xscreensaver-command --lock'
alias trr=transmission-remote

# python
alias 'make-virtualenv'='virtualenv virtualenv --prompt "($(basename $(pwd))) "'
alias pylab='ipython --pylab'

# backups
alias snapshot='sudo zfs snapshot zpool/crypt/home@$(date -u +%FT%TZ)'
alias backup='borg create /mnt/babel/$(hostname)::$(date +%F) ~ --exclude sh:**/.stack-work --exclude sh:**/.stack --one-file-system'

alias listeners='lsof -i -P | headgrep LISTEN'

# docker / kubernetes
alias k=kubectl
alias kl='kubectl --context=local'
alias d=docker

alias first_pod="awk 'NR > 1 && !/nginx/ { print \$1; exit 0;}'"
alias deploy_image='jq -r .spec.template.spec.containers[0].image'
alias pod_image='jq -r .spec.containers[0].image'
alias deploy_container='jq .spec.template.spec.containers[0]'

alias vm='gcloud compute instances'
alias gssh='gcloud compute ssh --ssh-flag=-A'

alias json_lines='jq -r ".[]"'

# https://stackoverflow.com/questions/78514306/how-do-i-tell-cargo-to-update-dependencies-beyond-the-current-versions-of-my-pro
alias cargo-upgrade='cargo +nightly update --breaking -Z unstable-options'

. ~/dotfiles/nix/bash_aliases
