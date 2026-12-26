#!/bin/sh
# lf previewer
#
# Usage: pv.sh FILE WIDTH HEIGHT HPOS VPOS MODE
# Only FILE is required when invoking manually.
#
# Optional tools are detected at runtime; the script works with POSIX tools
# alone (file, tar, unzip, xxd/hexdump, ...). Homebrew/local paths are added so
# tools are found even when lf is launched with a minimal PATH.

f=$1
w=${2:-80}
h=${3:-40}

PATH="$PATH:/usr/local/bin:/opt/homebrew/bin:$HOME/.local/bin"
export PATH

case "$w" in ''|*[!0-9]*) w=80 ;; esac
case "$h" in ''|*[!0-9]*) h=40 ;; esac
[ "$w" -gt 0 ] 2>/dev/null || w=80
[ "$h" -gt 0 ] 2>/dev/null || h=40
body=$h

has() { command -v "$1" >/dev/null 2>&1; }

limit() { head -n "$body"; }

human_size() {
    awk -v n="${1:-0}" 'BEGIN {
        split("B KiB MiB GiB TiB", u, " ")
        i = 1
        while (n >= 1024 && i < 5) { n /= 1024; i++ }
        if (i == 1) printf "%d %s\n", n, u[1]
        else printf "%.1f %s\n", n, u[i]
    }'
}

supports_sixel() {
    [ -n "${TMUX:-}" ] && return 1
    [ -n "${STY:-}" ] && return 1
    case "${TERM:-}" in
        xterm-ghostty|ghostty|foot|foot-extra|foot-direct|wezterm|mlterm|contour|yaft*|*sixel*) return 0 ;;
    esac
    case "${TERM_PROGRAM:-}" in
        ghostty|WezTerm|foot) return 0 ;;
    esac
    return 1
}

if [ -z "$f" ]; then
    exit 0
fi

if [ -L "$f" ]; then
    target=$(readlink "$f" 2>/dev/null)
    if [ ! -e "$f" ]; then
        printf '\033[1;36m%s\033[0m -> %s\n\n\033[31mbroken symlink\033[0m\n' "${f##*/}" "$target"
        exit 0
    fi
fi

if [ ! -e "$f" ]; then
    printf 'missing: %s\n' "$f"
    exit 0
fi

if [ -d "$f" ]; then
    ls -la "$f" 2>/dev/null | limit
    exit 0
fi

if [ ! -f "$f" ]; then
    printf '\033[1m%s\033[0m\n\n' "${f##*/}"
    file -b -L "$f" 2>/dev/null | limit
    ls -ld "$f" 2>/dev/null | limit
    exit 0
fi

if [ ! -s "$f" ]; then
    printf '\033[1m%s\033[0m\n\n(empty file)\n' "${f##*/}"
    exit 0
fi

base=${f##*/}
case "$base" in
    ?*.*) ext=${base##*.} ;;
    *) ext= ;;
esac
ext=$(printf '%s' "$ext" | tr '[:upper:]' '[:lower:]')

mime=$(file -b --mime-type -L "$f" 2>/dev/null | head -n 1)
[ -n "$mime" ] || mime=application/octet-stream
bytes=$(wc -c < "$f" 2>/dev/null | tr -d ' ')
case "$bytes" in ''|*[!0-9]*) bytes=0 ;; esac

text_preview() {
    # JSON
    if [ "$ext" = json ] || [ "$mime" = application/json ]; then
        if has jq && jq empty "$f" >/dev/null 2>&1; then
            jq -C . "$f" 2>/dev/null | limit
            return 0
        fi
        if has python3 && python3 -m json.tool "$f" >/dev/null 2>&1; then
            python3 -m json.tool "$f" 2>/dev/null | limit
            return 0
        fi
    fi

    # Markdown
    case "$ext" in
        md|markdown|mkd)
            if has glow; then
                out=$(glow -w "$w" "$f" 2>/dev/null | limit)
                if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
            fi
            if has mdcat; then
                out=$(mdcat "$f" 2>/dev/null | limit)
                if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
            fi
            ;;
    esac

    # Syntax highlighting
    if has bat; then
        out=$(bat --style=plain --paging=never --color=always --theme=ansi "$f" 2>/dev/null | limit)
        if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
    fi
    if has batcat; then
        out=$(batcat --style=plain --paging=never --color=always --theme=ansi "$f" 2>/dev/null | limit)
        if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
    fi
    if has highlight; then
        out=$(highlight -O ansi "$f" 2>/dev/null | limit)
        if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
    fi
    if has pygmentize; then
        out=$(pygmentize -g "$f" 2>/dev/null | limit)
        if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
    fi

    # Plain fallback: strip terminal escape/control bytes from untrusted text.
    LC_ALL=C tr -d '\000-\010\013-\037\177' < "$f" 2>/dev/null | limit
}

image_info() {
    printf '\033[1m%s\033[0m\n' "$base"
    printf 'type: %s\n' "$mime"
    printf 'size: %s (%s bytes)\n' "$(human_size "$bytes")" "$bytes"
    if has sips; then
        sips -g pixelWidth -g pixelHeight -g format "$f" 2>/dev/null | sed -n 's/^  //p' | limit
    elif has identify; then
        identify "$f" 2>/dev/null | limit
    else
        file -b -L "$f" 2>/dev/null | limit
    fi
    printf '\n\033[2minstall chafa for inline image previews\033[0m\n'
}

image_preview() {
    if has chafa; then
        if supports_sixel; then
            if chafa --size "${w}x${h}" --format sixel "$f" 2>/dev/null; then
                return 0
            fi
        fi
        if chafa --size "${w}x${h}" --format symbols --colors 256 "$f" 2>/dev/null; then
            return 0
        fi
    fi
    if has img2txt; then
        out=$(img2txt -W "$w" -H "$h" "$f" 2>/dev/null | limit)
        if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
    fi
    image_info
}

pdf_preview() {
    if has pdftotext; then
        out=$(pdftotext -layout "$f" - 2>/dev/null | limit)
        if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
    fi
    if has mutool; then
        out=$(mutool draw -F txt -o - "$f" 2>/dev/null | limit)
        if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
    fi
    printf '\033[1m%s\033[0m\n' "$base"
    printf 'type: %s\n' "$mime"
    printf 'size: %s\n' "$(human_size "$bytes")"
    if has mdls; then
        mdls -name kMDItemTitle -name kMDItemAuthors -name kMDItemNumberOfPages -name kMDItemContentCreatorName "$f" 2>/dev/null | grep -v '(null)' | limit
    fi
    file -b -L "$f" 2>/dev/null | limit
    printf '\n\033[2minstall poppler for PDF text previews\033[0m\n'
}

stream_preview() {
    comp=$1
    if ! has "$comp"; then
        printf '\033[1m%s\033[0m\n' "$base"
        file -b -L "$f" 2>/dev/null | limit
        return 0
    fi
    if "$comp" -dc "$f" 2>/dev/null | head -c 4096 | LC_ALL=C od -An -tx1 | grep -q ' 00'; then
        printf '\033[1m%s\033[0m\n' "$base"
        printf 'type: %s\n' "$mime"
        printf 'size: %s\n' "$(human_size "$bytes")"
        printf '(compressed binary data)\n'
        return 0
    fi
    out=$("$comp" -dc "$f" 2>/dev/null | LC_ALL=C tr -d '\000-\010\013-\037\177' | limit)
    if [ -n "$out" ]; then
        printf '%s\n' "$out"
        return 0
    fi
    printf '\033[1m%s\033[0m\n' "$base"
    printf 'type: %s\n' "$mime"
    printf 'size: %s\n' "$(human_size "$bytes")"
    file -b -L "$f" 2>/dev/null | limit
}

archive_preview() {
    out=
    case "$base" in
        *.tar|*.tar.*|*.tgz|*.tbz|*.tbz2|*.txz|*.tzst|*.taz)
            out=$(tar -tf "$f" 2>/dev/null | limit)
            if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
            ;;
        *.gz|*.gzip)
            stream_preview gzip; return 0 ;;
        *.bz2|*.bzip2)
            stream_preview bzip2; return 0 ;;
        *.xz|*.lzma)
            stream_preview xz; return 0 ;;
        *.zst|*.zstd)
            stream_preview zstd; return 0 ;;
        *.lz4)
            stream_preview lz4; return 0 ;;
        *.zip|*.jar|*.war|*.apk|*.ipa|*.epub|*.xpi)
            if has unzip; then
                out=$(unzip -Z1 "$f" 2>/dev/null | limit)
                if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
            fi
            if has bsdtar; then
                out=$(bsdtar -tf "$f" 2>/dev/null | limit)
                if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
            fi
            ;;
        *.rar)
            if has unrar; then
                out=$(unrar lb "$f" 2>/dev/null | limit)
                if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
            fi
            if has bsdtar; then
                out=$(bsdtar -tf "$f" 2>/dev/null | limit)
                if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
            fi
            ;;
        *.7z)
            for tool in 7zz 7z; do
                if has "$tool"; then
                    out=$("$tool" l -ba "$f" 2>/dev/null | limit)
                    if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
                fi
            done
            ;;
        *.deb|*.rpm)
            if has bsdtar; then
                out=$(bsdtar -tf "$f" 2>/dev/null | limit)
                if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
            fi
            if [ "$ext" = deb ] && has ar; then
                out=$(ar t "$f" 2>/dev/null | limit)
                if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
            fi
            ;;
    esac

    # Fallback by MIME type for archives with non-standard extensions.
    case "$mime" in
        application/zip)
            if has unzip; then
                out=$(unzip -Z1 "$f" 2>/dev/null | limit)
                if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
            fi
            ;;
        application/x-tar)
            out=$(tar -tf "$f" 2>/dev/null | limit)
            if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
            ;;
        application/gzip|application/x-gzip)
            stream_preview gzip; return 0 ;;
        application/x-bzip2)
            stream_preview bzip2; return 0 ;;
        application/x-xz)
            stream_preview xz; return 0 ;;
        application/zstd)
            stream_preview zstd; return 0 ;;
        application/x-rar|application/x-rar-compressed)
            if has unrar; then
                out=$(unrar lb "$f" 2>/dev/null | limit)
                if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
            fi
            ;;
        application/x-7z-compressed)
            for tool in 7zz 7z; do
                if has "$tool"; then
                    out=$("$tool" l -ba "$f" 2>/dev/null | limit)
                    if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
                fi
            done
            ;;
    esac

    printf '\033[1m%s\033[0m\n' "$base"
    printf 'type: %s\n' "$mime"
    printf 'size: %s\n' "$(human_size "$bytes")"
}

office_preview() {
    out=
    if has textutil; then
        out=$(textutil -convert txt -stdout "$f" 2>/dev/null | limit)
        if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
    fi
    if has unzip && has perl; then
        case "$ext" in
            docx|docm)
                out=$(unzip -p "$f" word/document.xml 2>/dev/null | perl -pe 's/<\/w:p>/\n/g; s/<[^>]+>//g; s/&amp;/&/g; s/&lt;/</g; s/&gt;/>/g; s/&quot;/\x22/g; s/&#39;/\x27/g' | limit)
                ;;
            odt|ods|odp)
                out=$(unzip -p "$f" content.xml 2>/dev/null | perl -pe 's/<\/text:p>/\n/g; s/<\/text:h>/\n/g; s/<[^>]+>//g' | limit)
                ;;
            xlsx|xlsm)
                out=$(unzip -p "$f" xl/sharedStrings.xml 2>/dev/null | perl -pe 's/<\/si>/\n/g; s/<[^>]+>//g; s/&amp;/&/g; s/&lt;/</g; s/&gt;/>/g; s/&quot;/\x22/g; s/&#39;/\x27/g' | limit)
                ;;
            pptx|pptm)
                out=$(
                    for part in $(unzip -Z1 "$f" 2>/dev/null | grep '^ppt/slides/slide.*\.xml$'); do
                        unzip -p "$f" "$part" 2>/dev/null | perl -pe 's/<\/a:p>/\n/g; s/<[^>]+>//g'
                    done | limit
                )
                ;;
        esac
        if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
    fi
    printf '\033[1m%s\033[0m\n' "$base"
    printf 'type: %s\n' "$mime"
    printf 'size: %s\n' "$(human_size "$bytes")"
}

media_preview() {
    out=
    if has ffprobe; then
        out=$(ffprobe -v error \
            -show_entries format=format_name,duration,size,bit_rate:stream=index,codec_type,codec_name,width,height,r_frame_rate,channels,sample_rate \
            -of default=noprint_wrappers=1 "$f" 2>/dev/null | limit)
        if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
    fi
    if has mediainfo; then
        out=$(mediainfo "$f" 2>/dev/null | limit)
        if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
    fi
    printf '\033[1m%s\033[0m\n' "$base"
    printf 'type: %s\n' "$mime"
    printf 'size: %s (%s bytes)\n' "$(human_size "$bytes")" "$bytes"
    if has mdls; then
        out=$(mdls -name kMDItemTitle -name kMDItemAuthors -name kMDItemDurationSeconds -name kMDItemPixelWidth -name kMDItemPixelHeight -name kMDItemCodecs -name kMDItemAudioBitRate -name kMDItemVideoBitRate "$f" 2>/dev/null | grep -v '(null)' | limit)
        if [ -n "$out" ]; then
            printf '%s\n' "$out"
            printf '\n\033[2minstall ffmpeg for detailed media info\033[0m\n'
            return 0
        fi
    fi
    file -b -L "$f" 2>/dev/null | limit
    printf '\n\033[2minstall ffmpeg for detailed media info\033[0m\n'
}

font_preview() {
    if has fc-scan; then
        out=$(fc-scan --format '%{family}\n%{style}\n%{fullname}\n' "$f" 2>/dev/null | limit)
        if [ -n "$out" ]; then printf '%s\n' "$out"; return 0; fi
    fi
    printf '\033[1m%s\033[0m\n' "$base"
    printf 'type: %s\n' "$mime"
    printf 'size: %s\n\n' "$(human_size "$bytes")"
    file -b -L "$f" 2>/dev/null | limit
}

binary_preview() {
    {
        printf '\033[1m%s\033[0m\n' "$base"
        printf 'type: %s\n' "$mime"
        printf 'size: %s (%s bytes)\n' "$(human_size "$bytes")" "$bytes"
        file -b -L "$f" 2>/dev/null | head -n 3
    } | limit
    lines=$((body - 7))
    if [ "$lines" -gt 0 ]; then
        printf '\n'
        if has xxd; then
            xxd -l $((lines * 16)) "$f" 2>/dev/null | head -n "$lines"
        elif has hexdump; then
            hexdump -C -n $((lines * 16)) "$f" 2>/dev/null | head -n "$lines"
        fi
    fi
}

# --- dispatch -------------------------------------------------------------

# Images (SVG is XML text)
if [ "$mime" = "image/svg+xml" ]; then
    text_preview
    exit 0
fi
case "$mime" in
    image/*)
        image_preview; exit 0 ;;
esac

# PDF
if [ "$ext" = pdf ] || [ "$mime" = application/pdf ]; then
    pdf_preview; exit 0
fi

# Office / rich text documents
case "$ext" in
    doc|docx|docm|odt|rtf|rtfd|xls|xlsx|xlsm|ppt|pptx|pptm|odp|ods)
        office_preview; exit 0 ;;
esac

# Archives / compressed files
case "$ext" in
    tar|tgz|tbz|tbz2|txz|tzst|taz|gz|gzip|bz2|bzip2|xz|lzma|zst|zstd|lz4|zip|jar|war|apk|ipa|epub|xpi|rar|7z|deb|rpm)
        archive_preview; exit 0 ;;
esac
case "$mime" in
    application/zip|application/x-tar|application/gzip|application/x-gzip|application/x-bzip2|application/x-xz|application/zstd|application/x-7z-compressed|application/x-rar|application/x-rar-compressed|application/x-ar|application/x-deb|application/x-rpm)
        archive_preview; exit 0 ;;
esac

# Audio / video
case "$mime" in
    audio/*|video/*)
        media_preview; exit 0 ;;
esac
case "$ext" in
    mp3|flac|wav|wave|ogg|oga|opus|m4a|m4b|aac|wma|aif|aiff|alac|ape|mid|midi|mp4|m4v|mkv|webm|avi|mov|qt|flv|wmv|mpg|mpeg|m2ts|mts|3gp|ogv|vob)
        media_preview; exit 0 ;;
esac

# Fonts
case "$mime" in
    font/*|application/font-sfnt|application/font-woff|application/font-woff2|application/x-font-ttf|application/x-font-otf|application/vnd.ms-opentype|application/vnd.ms-fontobject)
        font_preview; exit 0 ;;
esac
case "$ext" in
    ttf|otf|ttc|woff|woff2|eot|pfb|pfa)
        font_preview; exit 0 ;;
esac

# Text
case "$mime" in
    text/*|application/json|application/xml|application/*+xml|application/javascript|application/x-javascript|application/x-sh|application/x-shellscript|application/x-perl|application/x-python|application/x-ruby|application/x-php|application/x-httpd-php|application/x-yaml|application/yaml|application/x-toml|application/toml|application/sql|application/x-ndjson|application/x-desktop|message/rfc822)
        text_preview; exit 0 ;;
esac
if [ "$mime" = "application/octet-stream" ] && ! head -c 4096 "$f" 2>/dev/null | LC_ALL=C od -An -tx1 | grep -q ' 00'; then
    text_preview
    exit 0
fi

# Binary
binary_preview
