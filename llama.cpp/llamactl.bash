# bash completion for llamactl (works with macOS bash 3.2 and newer)

# Preset used by the installed service, else the default.
_llamactl_preset() {
    local file p=
    if [[ $OSTYPE == darwin* ]]; then
        file=$HOME/Library/LaunchAgents/local.llamactl.router.plist
        [[ -f $file ]] && p=$(sed -n '/<string>--models-preset<\/string>/{n;s/.*<string>\(.*\)<\/string>.*/\1/p;}' "$file")
    else
        file=${XDG_CONFIG_HOME:-$HOME/.config}/systemd/user/llamactl-router.service
        [[ -f $file ]] && p=$(sed -n 's/^ExecStart=.*"--models-preset" "\([^"]*\)".*/\1/p' "$file")
    fi
    printf '%s\n' "${p:-$HOME/.config/llama/models.ini}"
}

# Full model IDs, plus short aliases that are unambiguous.
_llamactl_models() {
    local ids
    [[ -r $1 ]] || return
    ids=$(sed -n 's/^[[:space:]]*\[\([^]]*\)\][[:space:]]*$/\1/p' "$1" | grep -vx '\*')
    printf '%s\n' "$ids"
    printf '%s\n' "$ids" | sed -E 's|.*/||; s/:.*//; s/-[Gg][Gg][Uu][Ff]$//; s/-[0-9]+(\.[0-9]+)?[Bb](-.*)?$//' |
        sort | uniq -u
}

_llamactl() {
    local line cur prev cmd action opts= words preset= i
    COMPREPLY=()
    # Split on whitespace ourselves: COMP_WORDS breaks model IDs at ':'.
    line=${COMP_LINE:0:COMP_POINT}
    read -r -a words <<< "$line"
    [[ $line == *[[:space:]] ]] && words+=("")
    i=$(( ${#words[@]} - 1 ))
    cur=${words[i]}
    prev=${words[i-1]}
    cmd=${words[1]}
    action=${words[2]}

    case $prev in
        --preset)
            compopt -o filenames 2>/dev/null
            local IFS=$'\n'
            COMPREPLY=($(compgen -f -- "$cur"))
            return ;;
        --host|--port|--ctx|--models-max|--models-memory-margin|--fit-target|--fit-target-mib|--sleep-idle-seconds)
            return ;;
    esac

    if (( i == 1 )); then
        opts="service model --help"
    elif (( i == 2 )); then
        case $cmd in
            service) opts="init start stop restart status --help" ;;
            model)   opts="add list remove load unload --help" ;;
        esac
    else
        case "$cmd $action" in
            "service init")   opts="--host --port --preset --models-max --models-memory-margin --fit-target --sleep-idle-seconds --spec-default --no-spec-default" ;;
            "service status") opts="--host --port" ;;
            "service "*)      ;;
            "model add")      opts="--ctx --largest --preset --host --port --fit-target-mib --skip-download --dry-run --explicit-paths" ;;
            "model list")     opts="--preset --host --port" ;;
            "model remove"|"model load"|"model unload")
                opts="--host --port"
                [[ $action == remove ]] && opts+=" --preset"
                if [[ $cur != -* ]]; then
                    for (( i = 3; i < ${#words[@]} - 1; i++ )); do
                        [[ ${words[i]} == --preset ]] && preset=${words[i+1]/#\~/$HOME}
                    done
                    opts=$(_llamactl_models "${preset:-$(_llamactl_preset)}")
                fi ;;
        esac
        [[ ($cmd == service || $cmd == model) && $cur == -* ]] && opts+=" --help"
    fi

    local IFS=$' \t\n'
    COMPREPLY=($(compgen -W "$opts" -- "$cur"))

    # readline only replaces the text after the last ':', so trim the rest.
    if [[ $cur == *:* && $COMP_WORDBREAKS == *:* ]]; then
        local head=${cur%"${cur##*:}"}
        for i in "${!COMPREPLY[@]}"; do
            COMPREPLY[i]=${COMPREPLY[i]#"$head"}
        done
    fi
}

complete -F _llamactl llamactl
