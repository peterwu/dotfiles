# Bash completion for dotsync.

# The ini that the command being completed would read.
_dotsync_ini() {
    local cmd=${1/#\~/$HOME} dir=.
    [[ $cmd == */* ]] && dir=${cmd%/*}
    if [[ $cmd == */* && -f $dir/dotsync.ini ]]; then
        printf '%s\n' "$dir/dotsync.ini"
    else
        printf '%s\n' "${XDG_CONFIG_HOME:-$HOME/.config}/dotsync/dotsync.ini"
    fi
}

# Repo paths listed in the ini.
_dotsync_keys() {
    awk -F= '/^[ \t]*\[/ { on = !/\[general\]/; next }
             on && NF > 1 && !/^[ \t]*[#;]/ {
                 gsub(/^[ \t]+|[ \t]+$/, "", $1); print $1 }' "$1" 2>/dev/null |
        sort -u
}

_dotsync_repo() {
    local repo
    repo=$(sed -n 's/^[ \t]*repo[ \t]*=[ \t]*//p' "$1" 2>/dev/null | head -n 1)
    printf '%s\n' "${repo/#\~/$HOME}"
}

_dotsync() {
    local cur=${COMP_WORDS[COMP_CWORD]} prev=${COMP_WORDS[COMP_CWORD-1]}
    local commands="status diff push pull mask unmask add purge"
    local ini cmd="" word words="" line
    COMPREPLY=()
    ini=$(_dotsync_ini "${COMP_WORDS[0]}")

    for word in "${COMP_WORDS[@]:1:COMP_CWORD-1}"; do
        case " $commands " in *" $word "*) cmd=$word; break ;; esac
    done

    case $prev in
        --for) words="linux macos" ;;
        --to)
            local repo
            repo=$(_dotsync_repo "$ini")
            [[ -d $repo ]] || return
            while IFS= read -r line; do
                [[ -d $repo/$line ]] && line+=/
                COMPREPLY+=("$line")
            done < <(cd "$repo" && compgen -f -- "$cur")
            [[ ${COMPREPLY[0]} == */ ]] && type compopt &>/dev/null &&
                compopt -o nospace
            return ;;
        -x|--exclude) words=$(_dotsync_keys "$ini") ;;
        *)
            if [[ $cur == -* ]]; then
                words="-h --help"
                case $cmd in
                    push|pull) words+=" -n --dry-run -f --force -x --exclude" ;;
                    status|diff) words+=" -x --exclude" ;;
                    purge) words+=" -n --dry-run -f --force" ;;
                    add) words+=" -n --dry-run --to --for" ;;
                esac
            elif [[ -z $cmd ]]; then
                words=$commands
            elif [[ $cmd != add ]]; then
                words=$(_dotsync_keys "$ini")
            fi ;;  # add: leave empty so bash completes file names
    esac

    while IFS= read -r line; do
        [[ -n $line ]] && COMPREPLY+=("$line")
    done < <(compgen -W "$words" -- "$cur")
}

complete -o default -F _dotsync dotsync
