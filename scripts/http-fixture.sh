#!/bin/sh
# The HTTP server of the boot tests (#1382): QEMU runs this for each TCP
# connection to 10.0.2.100 port 80 (scripts/qemu-test-lib.sh), with the
# connection on standard input and output, and the arguments WORK, the
# test's directory, and SOURCE, the source fixture's tree, which
# make-test-packages makes in build/package-source/ARCH.  It reads one
# request, answers it, and ends, which closes the connection.
#
#   /hello.txt  a line, with a Content-Length
#   /split      the same, sent in three parts with a pause before each of
#               the last two: the status line, the rest of the head, and
#               the body.  The reader gets the head in two reads, and the
#               head ends where a read ends (#1640)
#   /big        500 lines of 40 bytes, 20000 in all, with no Content-Length,
#               so that the body ends when the connection closes
#   /source/PATH
#               SOURCE/MODE/PATH, with a Content-Length: the source
#               fixture, which florist install reads (#2390), as MODE, the
#               one that WORK/source-mode names, good unless another has
#               been chosen
#   /source-mode/MODE
#               choose MODE, one of good, changed, older, hash and stale,
#               for the requests after it, and answer with a line
#   anything    else 404, with a short body
#
# A PUT (#1431) goes to http-put-fixture.py, which reads its body, saves
# it for /upload/NAME, and answers. The shell's read takes a byte at a
# time from the connection, so the body is still there for it. A DELETE
# (#1432) goes there too, and removes what a PUT saved.
#
# The self tests' Network http test checks what it reads against these.

CR=$(printf '\r')
WORK=${1:-}
SOURCE=${2:-}

not_found () {
    printf 'HTTP/1.1 404 Not Found\r\n'
    printf 'Content-Type: text/plain\r\n'
    printf 'Content-Length: 10\r\n'
    printf 'Connection: close\r\n\r\n'
    printf 'not found\n'
}

read -r method target version || exit 0

# The fields, up to the blank line that ends the head, with the two that
# say how a PUT's body ends.
encoding=
length=
while read -r line; do
    line=${line%"$CR"}
    [ -z "$line" ] && break
    case "$line" in
        [Tt]ransfer-[Ee]ncoding:*) encoding=$(echo "${line#*:}" | tr -d ' ') ;;
        [Cc]ontent-[Ll]ength:*) length=$(echo "${line#*:}" | tr -d ' ') ;;
    esac
done

if [ "$method" = PUT ] || [ "$method" = DELETE ]; then
    exec python3 "$(dirname "$0")/http-put-fixture.py" \
        "$method" "$target" "$encoding" "$length"
fi

case "$target" in
    /hello.txt | /split)
        text='Hello from the http fixture.'
        printf 'HTTP/1.1 200 OK\r\n'
        [ "$target" = /split ] && sleep 0.2
        printf 'Content-Type: text/plain\r\n'
        printf 'Content-Length: %d\r\n' $((${#text} + 1))
        printf 'Connection: close\r\n\r\n'
        [ "$target" = /split ] && sleep 0.2
        printf '%s\n' "$text"
        ;;
    /big)
        printf 'HTTP/1.0 200 OK\r\n'
        printf 'Content-Type: text/plain\r\n\r\n'
        awk 'BEGIN {
                 for (i = 1; i <= 500; i++)
                     printf "%05d%s\n", i, "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx"
             }'
        ;;
    /source-mode/good | /source-mode/changed | /source-mode/older | \
    /source-mode/hash | /source-mode/stale)
        if [ -z "$WORK" ]; then
            not_found
            exit 0
        fi
        mode=${target#/source-mode/}
        printf '%s\n' "$mode" > "$WORK/source-mode"
        text="the source fixture is $mode"
        printf 'HTTP/1.1 200 OK\r\n'
        printf 'Content-Type: text/plain\r\n'
        printf 'Content-Length: %d\r\n' $((${#text} + 1))
        printf 'Connection: close\r\n\r\n'
        printf '%s\n' "$text"
        ;;
    /source/*)
        path=${target#/source/}
        mode=good
        if [ -n "$WORK" ] && [ -f "$WORK/source-mode" ]; then
            mode=$(cat "$WORK/source-mode")
        fi
        file="$SOURCE/$mode/$path"
        case "$path" in
            *..*) file= ;;
        esac
        if [ -z "$SOURCE" ] || [ -z "$file" ] || [ ! -f "$file" ]; then
            not_found
            exit 0
        fi
        printf 'HTTP/1.1 200 OK\r\n'
        printf 'Content-Type: application/octet-stream\r\n'
        printf 'Content-Length: %d\r\n' $(($(wc -c < "$file")))
        printf 'Connection: close\r\n\r\n'
        cat "$file"
        ;;
    *)
        not_found
        ;;
esac
