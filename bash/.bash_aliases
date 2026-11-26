delete_docker_containers () {
  docker_containers=$(docker ps -aq --format '{{.ID}} {{.Names}}' | awk '{if ($2 !~ /k3d-acme/) { print $1 } }')
  if ! [ "${docker_containers}" = "" ]; then
    docker rm -f ${docker_containers}
  fi
  docker network prune -f
  docker volume prune -f
}

delete_all_docker_containers() {
  docker_containers=$(docker ps -aq)
  if ! [ "${docker_containers}" = "" ]; then
    docker rm -f ${docker_containers}
  fi
  docker network prune -f
  docker volume prune -f
}

ORIGPATH=${PATH}

goversion() {
  if [ -z $1 ]; then
    export PATH=${ORIGPATH}
  else
    export PATH=/usr/lib/go-"${1}"/bin:${PATH}
  fi
}

# system
alias rc-packages="dpkg -l | grep ^rc | awk '{ print $2 }' | xargs"
alias drrc="sudo apt purge $(rc-packages)"

# editor
alias enw="emacs -nw"
alias ecl="emacsclient"
alias vim="emacs -nw"
alias vvim=/usr/bin/vim

# fun stuff
alias please="sudo"

# other stuff
alias ff="find . -type f -name"

# shell
alias histoff="set +o history"
alias histon="set -o history"

# git
alias gg="git cola 2>/dev/null"
alias gap="git add -p"
alias gs="git status"
alias gca="git commit --amend --no-edit"
alias gcae="git commit --amend"
alias gacar="git add . && git commit --amend --no-edit && git review -v"
alias gpp="git pull -p"
alias gl="git log"
alias gls="git log --stat"
alias gr="git review -v"
alias reset-hard="git reset --hard origin/master && git checkout -- . && git checkout master && git reset --hard origin/master && git pull && git submodule foreach --recursive git reset --hard && git submodule update --init --recursive"
alias grm="git rebase master"
alias gsu="git submodule update --init --recursive"

# maven
alias mvci="mvn clean install"
alias mvcis="mvn clean install -Dpmd.skip -DcheckStyle.skip -DskipTests"
alias dpsa="docker ps -a"
alias drmf="delete_docker_containers"
alias drmfa="delete_all_docker_containers"
alias drm="docker rm -f"
alias dcu="docker context use"
alias kc="kubectl"
alias xclip="xclip -selection clipboard"
alias rpo="rpoisel"

# cluster
alias dkc="docker compose"
complete -F _complete_alias dkc
alias pkc="podman compose"
complete -F _complete_alias pkc

alias kc=kubectl
complete -F __start_kubectl kc
alias kcd="KUBECTL_EXTERNAL_DIFF=meld kubectl diff -f <(kustomize build .)"
alias kctx="kubectx"
alias kns="kubens"

alias ku=kustomize
alias kub="kustomize build . | yq eval -C"
alias kubl="kustomize build . | yq eval -C | less -R"

# utilities
alias bc="bc -l"
alias to_upper="tr a-z A-Z"
alias lgc="labgrid-client"

# Known identities, keyed by a short handle used on the command line.
declare -A GIT_IDENTITY_NAME GIT_IDENTITY_EMAIL
GIT_IDENTITY_NAME[htl]="Rainer Poisel"
GIT_IDENTITY_EMAIL[htl]="rainer@honeytreelabs.com"
GIT_IDENTITY_NAME[ef]="Rainer Poisel"
GIT_IDENTITY_EMAIL[ef]="rainer@embedded-focus.com"

# Rewrite the last N commits in a linear history with a known identity.
# Usage: resign <identity> [number-of-commits]
resign() {
    local key=${1-} count=${2:-1}
    if ! [[ $count =~ ^[1-9][0-9]*$ ]]; then
        echo 'usage: resign <identity> [positive number of commits]' >&2
        echo 'known identities: '"${!GIT_IDENTITY_NAME[*]}" >&2
        return 2
    fi

    local name=${GIT_IDENTITY_NAME[$key]-} email=${GIT_IDENTITY_EMAIL[$key]-}
    if [[ -z $name || -z $email ]]; then
        echo "resign: unknown identity '$key'" >&2
        echo 'known identities: '"${!GIT_IDENTITY_NAME[*]}" >&2
        return 2
    fi

    # Store shell-quoted identity values in the rebase todo so they
    # are still available if the rebase is resumed in another shell.
    local exec_cmd="name='${name//\'/\'\\\'\'}'; email='${email//\'/\'\\\'\'}';"
    exec_cmd+='
        original=$(git log -1 --format=%B) &&
        filtered=$(printf "%s\n" "$original" |
            sed "/^[[:blank:]]*Co-Authored-By[[:blank:]]*:/Id") &&
        message=$(printf "%s\n" "$filtered" |
            git interpret-trailers --if-exists=replace --if-missing=add
            --trailer "Signed-off-by: $name <$email>") &&
        printf "%s\n" "$message" |
            GIT_COMMITTER_NAME="$name" GIT_COMMITTER_EMAIL="$email"
            git commit --amend --only --allow-empty --gpg-sign
            --cleanup=verbatim --author="$name <$email>" -F -
    '
    exec_cmd=${exec_cmd//$'\n'/ }

    GIT_SEQUENCE_EDITOR=true git rebase -i \
        --no-autosquash --reschedule-failed-exec \
        --exec "$exec_cmd" "HEAD~$count"
}
