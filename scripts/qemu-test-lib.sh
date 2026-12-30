# What the boot tests under QEMU (test-clock, test-boot) share, and
# test-bochs, which replaces the functions that drive QEMU.  A test
# sets HERE to the directory of its script, and sources this:
#
#   HERE=$(cd "$(dirname "$0")" && pwd)
#   . "$HERE/qemu-test-lib.sh"
#
# It sets WORK, a new directory for the test's files, DISK, the test's
# disk image, MONITOR, QEMU's monitor, QMP, its QMP socket, which the
# USB keyboard and mouse are driven through (#1779), CONSOLE, the copy of
# the console that the menu's serial-console entries write to COM2
# (#904), COM2_IN, the pipe that send_line writes to COM2 through, and
# the first user's name and password.  The tests need $QEMU_SYSTEM, the
# QEMU for ARCH (scripts/arch.sh: qemu-system-i386 for i686 and
# qemu-system-x86_64 for x86_64), qemu-img and python3.
#
# A test sends its commands with send_line. The menu's serial-console
# entries have serial-input too, which gives what comes in on COM2 to
# input as keys (#2378). QEMU holds those bytes until Rose reads them, so
# none are lost while Rose is busy, as in a checkpoint, where the PS/2
# keyboard drops keys after 16 bytes (#2113). On a boot where
# serial-input doesn't read COM2, send_line types the line instead.
# type_text and press type on the PS/2 keyboard, for:
#
#   - the checks of keys themselves: typing during a checkpoint and
#     ahead of a command, line editing, completion, Ctrl-C, and input
#     discarded at a restore;
#   - keys that have no character, such as Tab, the arrows and Ctrl-C;
#   - the install's confirmation, which restore reads from the PS/2
#     keyboard itself (test-refuse, #836).
#
# A line is sent whole one way or the other. A key pressed straight after
# a send_line can arrive before the line, which can still be waiting on
# COM2, so a test waits for the line's effect first.
#
# The machine has QEMU_MEMORY megabytes, MIN_MEMORY (scripts/arch.sh: 96
# on i686, 128 on x86_64) unless the test sets it before sourcing this.
#
# The tests choose the menu's last entry, which is the serial-console one,
# and read results from CONSOLE, where nothing scrolls away, rather than
# from the screen. The kernel's log is in $WORK/serial, from COM1. QEMU
# empties both files each time it starts, so a test that needs a boot's
# text after the next boot copies it first.
#
# With PS2_TRACE set, start_qemu keeps each boot's CONSOLE and serial in
# console.prev and serial.prev, and logs QEMU's PS/2 keyboard to
# $WORK/ps2-N.log for boot N (qemu-ps2-trace.py, which needs gdb), and
# the keys the test types go to $WORK/keys.log. Then a lost key shows
# whether QEMU dropped it or Rose did (#1830).
#
# WORK is made in ROSE_TEST_DIR, ~/scratch by default, and not in /tmp:
# where /tmp is a small tmpfs, the disk images of a few tests, which a
# failed test keeps, can fill it.

. "$HERE/arch.sh"


ROSE_TEST_DIR=${ROSE_TEST_DIR:-$HOME/scratch}
mkdir -p "$ROSE_TEST_DIR" || exit 2
WORK=$(mktemp -d "$ROSE_TEST_DIR/rose-test.XXXXXX") || exit 2
DISK=$WORK/disk.img
MONITOR=$WORK/monitor
QMP=$WORK/qmp
CONSOLE=$WORK/console
COM2_IN=$WORK/com2-in
# Where the HTTP fixture saves the body of a PUT to /upload/NAME (#1431).
export ROSE_PUT_DIR=$WORK/put
QEMU_MEMORY=${QEMU_MEMORY:-$MIN_MEMORY}
install_seconds=${ROSE_TEST_INSTALL_SECONDS:-1200}
# How long an install may take, on the host's clock. On CI one takes 8 to
# 13 minutes, from QEMU's start to the restart; one that stalls fails
# after 20, inside CI's 90 for the job. A slower machine sets
# ROSE_TEST_INSTALL_SECONDS: the nightly build's two cores need more than
# 20 minutes.
NETWORK_CARD=${NETWORK_CARD:-virtio}
# The machine's network card: virtio (#293) or e1000 (#1760), which
# start_qemu gives the guest, or none, as under Bochs. check_install
# requires the test of the card's driver (#295, #1760), and the machine's
# other devices, only with a card, which only QEMU's machine has.
case $NETWORK_CARD in
    virtio) card_device=virtio-net-pci card_process=virtio_net
            card_test=virtio-net ;;
    e1000) card_device=e1000 card_process=e1000 card_test=e1000 ;;
    none) ;;
    *) echo "NETWORK_CARD must be virtio, e1000 or none" >&2; exit 2 ;;
esac
if [ -n "${PS2_TRACE:-}" ]; then
    command -v gdb > /dev/null || { echo "PS2_TRACE needs gdb" >&2; exit 2; }
    export KEYLOG=$WORK/keys.log
fi
first_user=fraser
first_password=rose

fail () {
    echo "FAIL: $1"
    echo "The screen:"
    screen 2> /dev/null
    stop_qemu
    exit 1
}

start_qemu () {
    # The machine is the one that the scripts in qemu boot, with a virtio
    # network card on QEMU's user-mode network in place of QEMU's default
    # e1000 (#293), or the e1000 with NETWORK_CARD=e1000 (#1760), in the
    # same slot, 3, so that it shares its line with the first UHCI
    # controller in the same way. QEMU runs cat for each TCP connection to 10.0.2.100
    # port 7, an echo server for the self tests' connection test (#301),
    # http-fixture.sh for each to port 80, an HTTP server for their
    # http test (#1382), and https-fixture.py for each to port 443, a TLS
    # 1.3 server for the boot test's https checks (#1867). HERE, the
    # scripts' directory, must have no comma, which would end QEMU's
    # option.
    #
    # Two UHCI controllers, for usb-uhci (#1778): the first in slot 4,
    # after the display (2) and the card (3), where its pin D is routed
    # to the card's interrupt line (11), which they share (#1965), with
    # a keyboard and a mouse in its two root ports, and the second in
    # slot 7, with a stick in its first port. Slot 7's pin D is routed to
    # another line (10), so that usb-uhci handles two lines, whose
    # interrupts can arrive while it is busy with either; slot 5 would be
    # on line 11 again (#2016). A third device on the first
    # would need a hub, which QEMU would add for it, and usb-uhci doesn't
    # set up hubs yet (#1783). The stick is a small blank image of its
    # own. QEMU would give the keys that the tests type to the USB
    # keyboard from the moment it is attached. So the USB keyboard is
    # bound to the display's console, and the monitor's keys, which come
    # from no console, go to the PS/2 keyboard, which the typing tests
    # use; the keys that QMP's input-send-event sends to the console vga
    # go to the USB keyboard (qemu-usb-input.py, #1779). The display is
    # QEMU's default, with an id for that. A mouse can't be bound to a
    # console: QEMU gives the PS/2 mouse the mouse's events until
    # usb-hid first polls the USB mouse, and the USB mouse from then on,
    # so the monitor's mouse_move moves the USB mouse once Rose is up
    # (#1779). The USB devices have ids, so that test-boot can unplug the
    # mouse and the stick, and plug them in again. The stick's image is a
    # -blockdev, which outlives its device, where a -drive would be
    # deleted with it. It starts with the pattern that block_probe reads
    # (scripts/usb-stick-pattern, #1780). A second stick's image, with a
    # FAT file system that holds the contract tree, is a -blockdev with no
    # device, which test-boot plugs in, in the second controller's second
    # port, to check it in //media (scripts/make-media-stick, ADR 0078,
    # #2035).
    #
    # With ROSE_TEST_CPU set, QEMU emulates that processor (-cpu), and
    # otherwise its default, which has no RDRAND or RDSEED. The tests keep
    # the default, so that random is seeded by the timing feeds alone;
    # test-random-boot runs once with RDRAND and RDSEED added to the
    # default (qemu32 or qemu64), for the hardware path (ADR 0016, #1870,
    # #1877).
    #
    # An OHCI controller in slot 6, with nothing plugged in, for
    # mmio_probe, which reads its registers through its memory BAR
    # (#1776). usb-uhci asks only for UHCI controllers, so it leaves this
    # one alone.
    #
    # COM2 is a socket that QEMU listens on, which logs what the guest
    # writes to CONSOLE whether or not a client is connected.
    # qemu-serial.py connects to it for the whole run, and passes on what
    # send_line writes to the pipe COM2_IN (#2378).
    rm -f "$MONITOR" "$QMP" "$WORK/com2" "$COM2_IN"
    if [ ! -f "$WORK/usb-stick" ]; then
        qemu-img create -f raw "$WORK/usb-stick" 1M > /dev/null
        python3 "$HERE/usb-stick-pattern" write "$WORK/usb-stick"
    fi
    if [ ! -f "$WORK/media-stick" ]; then
        sh "$HERE/make-media-stick" \
            "$HERE/../build/library-generated/rose/core/tests/contract.zip" \
            "$WORK/media-stick"
    fi
    if [ -n "${PS2_TRACE:-}" ]; then
        [ -f "$CONSOLE" ] && cat "$CONSOLE" >> "$WORK/console.prev"
        [ -f "$WORK/serial" ] && cat "$WORK/serial" >> "$WORK/serial.prev"
    fi
    "$QEMU_SYSTEM" -m "$QEMU_MEMORY" -display none -serial file:"$WORK/serial" \
        -vga none -device VGA,id=vga,addr=2 \
        -chardev socket,id=com2,path="$WORK/com2",server=on,wait=off,logfile="$CONSOLE" \
        -serial chardev:com2 \
        -netdev "user,id=net0,guestfwd=tcp:10.0.2.100:7-cmd:cat,guestfwd=tcp:10.0.2.100:80-cmd:sh $HERE/http-fixture.sh $WORK $HERE/../build/package-source/$ARCH,guestfwd=tcp:10.0.2.100:443-cmd:python3 $HERE/https-fixture.py" \
        -device "${card_device:-virtio-net-pci}",netdev=net0 \
        -device piix3-usb-uhci,addr=4,id=uhci0 \
        -device piix3-usb-uhci,addr=7,id=uhci1 \
        -device pci-ohci,addr=6 \
        -device usb-kbd,bus=uhci0.0,port=1,display=vga,id=usbkbd \
        -device usb-mouse,bus=uhci0.0,port=2,id=usbmouse \
        -blockdev driver=raw,node-name=stick,file.driver=file,file.filename="$WORK/usb-stick" \
        -device usb-storage,bus=uhci1.0,port=1,drive=stick,id=usbstick \
        -blockdev driver=raw,node-name=mediastick,file.driver=file,file.filename="$WORK/media-stick" \
        -monitor unix:"$MONITOR",server,nowait \
        -qmp unix:"$QMP",server,nowait -pidfile "$WORK/pid" \
        -drive file="$DISK",index=0,if=ide,format=raw \
        ${ROSE_TEST_CPU:+-cpu "$ROSE_TEST_CPU"} "$@" \
        > "$WORK/qemu.log" 2>&1 &
    mkfifo "$COM2_IN"
    python3 "$HERE/qemu-serial.py" "$WORK/com2" "$COM2_IN" \
        > "$WORK/qemu-serial.log" 2>&1 &
    echo $! > "$WORK/serial-pid"
    sleep 2
    if [ -n "${PS2_TRACE:-}" ]; then
        ps2_boot=$(( ${ps2_boot:-0} + 1 ))
        PS2LOG=$WORK/ps2-$ps2_boot.log gdb -p "$(cat "$WORK/pid")" -batch \
            -iex "set debuginfod enabled on" -x "$HERE/qemu-ps2-trace.py" \
            > "$WORK/gdb-$ps2_boot.out" 2>&1 &
        # gdb fetches QEMU's symbols first, which can take a while.
        for i in $(seq 60); do
            grep -q attached "$WORK/ps2-$ps2_boot.log" 2>/dev/null && break
            sleep 1
        done
    fi
}

monitor () {
    # monitor COMMAND: send COMMAND to QEMU's monitor
    python3 - "$MONITOR" "$1" <<'EOF'
import socket, sys, time
c = socket.socket(socket.AF_UNIX)
c.connect(sys.argv[1])
c.sendall((sys.argv[2] + "\n").encode())
time.sleep(0.3)
EOF
}

wait_for_grub_menu () {
    # wait_for_grub_menu [SECONDS]: wait until GRUB has drawn its menu,
    # before the keys that choose an entry. GRUB switches the display to
    # 1024x768 (gfxmode in both grub.cfg files) as it draws the menu;
    # until then the screen is the BIOS's text mode. Keys sent before
    # the menu are lost: on a loaded host the disk's menu took 30
    # seconds, the Enter after twelve seconds of End never arrived, and
    # GRUB stayed at its menu (#1464). After SECONDS (default 180), go
    # on anyway.
    deadline=$(( $(date +%s) + ${1:-180} ))
    dump="$MONITOR.screen.ppm"
    while :; do
        rm -f "$dump"
        monitor "screendump $dump"
        head -c 16 "$dump" 2> /dev/null | tr '\n' ' ' \
            | grep -q "^P6 1024 768 " && break
        [ "$(date +%s)" -lt "$deadline" ] || break
        sleep 1
    done
    rm -f "$dump"
}

press_grub_enter () {
    # press_grub_enter: press Enter at GRUB's menu, and again while the
    # screen is still the menu as it was. On a loaded host GRUB redraws
    # its menu slowly after each key, and can lose a key that comes
    # meanwhile (#1464).
    menu="$MONITOR.menu.ppm"
    now="$MONITOR.now.ppm"
    # The menu as it is once GRUB has caught up with the keys before:
    # two dumps a second apart that are the same.
    rm -f "$menu" "$now"
    monitor "screendump $menu"
    tries=0
    while [ $tries -lt 30 ]; do
        sleep 1
        monitor "screendump $now"
        cmp -s "$menu" "$now" && break
        mv "$now" "$menu"
        tries=$((tries + 1))
    done
    tries=0
    while [ $tries -lt 5 ]; do
        monitor "sendkey ret"
        sleep 5
        rm -f "$now"
        monitor "screendump $now"
        cmp -s "$menu" "$now" || break
        tries=$((tries + 1))
    done
    rm -f "$menu" "$now"
}

choose_last_entry () {
    # Choose the last entry of the GRUB menu, which is text mode on the
    # install media and the boot disk: the first is the framebuffer. On
    # the install media, it is the test install, with self-tests on the
    # kernel's command line (#1009). Once the menu is drawn, End is
    # pressed four times, a second apart, which stops its countdown and
    # does nothing more however often it is pressed.
    wait_for_grub_menu
    i=0
    while [ $i -lt 4 ]; do
        monitor "sendkey end"
        sleep 1
        i=$((i + 1))
    done
    press_grub_enter
}

choose_entry_from_bottom () {
    # choose_entry_from_bottom N: choose the entry N above the last of the
    # GRUB menu, as choose_last_entry does, but then with N presses of Up.
    wait_for_grub_menu
    i=0
    while [ $i -lt 4 ]; do
        monitor "sendkey end"
        sleep 1
        i=$((i + 1))
    done
    i=0
    while [ $i -lt "$1" ]; do
        monitor "sendkey up"
        sleep 1
        i=$((i + 1))
    done
    press_grub_enter
}

choose_entry () {
    # choose_entry N: choose entry N of the GRUB menu, counting from 0,
    # as choose_last_entry does, but with Home and then N presses of Down.
    # On the install media with a disk that has Rose, entry 0 boots the
    # disk, entries 1 and 2 update it, with the framebuffer and in text
    # mode (#830, #1092), entry 3 installs, entry 4 installs, erasing it
    # (#836), and entry 5 is the test install with the framebuffer
    # (#1088). With no Rose on the disk, the install entries start at 0,
    # and entry 4 installs from memory (#1773).
    wait_for_grub_menu
    i=0
    while [ $i -lt 4 ]; do
        monitor "sendkey home"
        sleep 1
        i=$((i + 1))
    done
    i=0
    while [ $i -lt "$1" ]; do
        monitor "sendkey down"
        sleep 1
        i=$((i + 1))
    done
    press_grub_enter
}

stop_qemu () {
    [ -f "$WORK/pid" ] && kill "$(cat "$WORK/pid")" 2> /dev/null
    [ -f "$WORK/serial-pid" ] && kill "$(cat "$WORK/serial-pid")" 2> /dev/null
    rm -f "$WORK/pid" "$WORK/serial-pid"
    sleep 2
}

screen () {
    python3 "$HERE/qemu-screen.py" "$MONITOR"
}

type_text () {
    # type_text TEXT: type TEXT (qemu-keys.py). Keys go on during a
    # checkpoint, which must not lose them (ADR 0030, #795)
    python3 "$HERE/qemu-keys.py" "$MONITOR" "$1"
}

press () {
    # press KEY...: press keys by their QEMU names, such as up or ctrl-s
    python3 "$HERE/qemu-keys.py" "$MONITOR" --key "$@"
}

serial_input_reading () {
    # serial_input_reading: true if serial-input reads COM2 on this boot,
    # as it says in CONSOLE when it starts and at each restore, and the
    # qemu-serial.py that start_qemu started still runs
    [ -f "$WORK/serial-pid" ] \
        && kill -0 "$(cat "$WORK/serial-pid")" 2> /dev/null \
        && grep -a -q "serial-input: reading COM2" "$CONSOLE" 2> /dev/null
}

send_line () {
    # send_line TEXT: send TEXT and Return to the console through COM2
    # and serial-input (#2378), or type them with type_text on a boot
    # where serial-input doesn't read COM2. It returns once the line is
    # on its way, so a test waits for the line's effect.
    if serial_input_reading; then
        timeout 10 sh -c 'printf "%s\r" "$1" > "$2"' sh "$1" "$COM2_IN" \
            || fail "could not send \"$1\" to COM2"
    else
        type_text "$1
"
    fi
}

type_line () {
    # type_line TEXT: send TEXT and Return with send_line on a boot where
    # serial-input reads COM2, which loses nothing. On any other boot,
    # type TEXT at the console, and press Enter once the
    # console has echoed all of it, as its copy in CONSOLE shows. QEMU's
    # keyboard drops keys when Rose doesn't read them for a second or so,
    # as in a checkpoint or while trellis starts, and the test would go
    # on with the line typed short and fail at some later check (#2286).
    # So a line that isn't echoed whole is cleared with Ctrl+U and typed
    # again, twice at most, and the output says so. The checks of key
    # delivery itself use type_text, which never retypes.
    if serial_input_reading; then
        send_line "$1"
        return 0
    fi
    attempt=1
    while :; do
        line_mark=$(console_mark)
        type_text "$1"
        line_deadline=$(( $(date +%s) + 10 ))
        while :; do
            console_since "$line_mark" | grep -a -q -F -- "$1" && break
            check_panic
            [ "$(date +%s)" -lt "$line_deadline" ] || break
            sleep 1
        done
        if console_since "$line_mark" | grep -a -q -F -- "$1"; then
            type_text "
"
            return 0
        fi
        seen=$(console_since "$line_mark" | tr -d '\r' | tail -1)
        [ $attempt -lt 3 ] \
            || fail "keys lost: typed \"$1\", the console showed \"$seen\""
        echo "Typing again: \"$1\" arrived as \"$seen\""
        press ctrl-u
        sleep 1
        attempt=$((attempt + 1))
    done
}

usb_input () {
    # usb_input --type TEXT | --hold KEY SECONDS | --move DX DY |
    #           --button BUTTON down|up: type on the USB keyboard, or move
    # or click the USB mouse, through QMP (qemu-usb-input.py, #1779)
    python3 "$HERE/qemu-usb-input.py" "$QMP" "$@"
}

# The wait_for functions look once a second, and give up when SECONDS
# have passed since they started, however long each look takes.

check_panic () {
    # check_panic: fail at once if the kernel has panicked, rather than
    # wait out a timeout for what can no longer come (#1468)
    panic=$(grep -a -m 1 "kernel panic" "$WORK/serial" 2> /dev/null) \
        || return 0
    fail "$(printf '%s' "$panic" | tr -d '\r')"
}

wait_for () {
    # wait_for TEXT SECONDS: wait until TEXT is on the screen
    deadline=$(( $(date +%s) + $2 ))
    while :; do
        screen | grep -q -- "$1" && return 0
        check_panic
        [ "$(date +%s)" -lt "$deadline" ] || return 1
        sleep 1
    done
}

wait_for_count () {
    # wait_for_count TEXT COUNT SECONDS: wait until COUNT lines on the
    # screen have TEXT
    deadline=$(( $(date +%s) + $3 ))
    while :; do
        [ "$(screen | grep -c -- "$1")" -ge "$2" ] && return 0
        check_panic
        [ "$(date +%s)" -lt "$deadline" ] || return 1
        sleep 1
    done
}

wait_for_serial () {
    # wait_for_serial TEXT SECONDS: wait until TEXT is in the serial log
    deadline=$(( $(date +%s) + $2 ))
    while :; do
        grep -q -- "$1" "$WORK/serial" 2> /dev/null && return 0
        check_panic
        [ "$(date +%s)" -lt "$deadline" ] || return 1
        sleep 1
    done
}

wait_for_checkpoint () {
    # wait_for_checkpoint SECONDS: wait until a checkpoint that starts
    # after now has ended. Each checkpoint writes "Entering checkpoint"
    # and then "Leaving checkpoint" to the serial log, so once there are
    # more of the second than there were of the first, one has.
    entered=$(grep -a -c "Entering checkpoint" "$WORK/serial")
    deadline=$(( $(date +%s) + $1 ))
    while :; do
        left=$(grep -a -c "Leaving checkpoint" "$WORK/serial")
        [ "$left" -gt "$entered" ] && return 0
        check_panic
        [ "$(date +%s)" -lt "$deadline" ] || return 1
        sleep 1
    done
}

wait_for_checkpoint_start () {
    # wait_for_checkpoint_start SECONDS: return at once if a checkpoint
    # is running, or else wait until the next one starts, so that a test
    # can act while it runs
    entered=$(grep -a -c "Entering checkpoint" "$WORK/serial")
    left=$(grep -a -c "Leaving checkpoint" "$WORK/serial")
    [ "$entered" -gt "$left" ] && return 0
    deadline=$(( $(date +%s) + $1 ))
    while :; do
        now=$(grep -a -c "Entering checkpoint" "$WORK/serial")
        [ "$now" -gt "$entered" ] && return 0
        check_panic
        [ "$(date +%s)" -lt "$deadline" ] || return 1
        sleep 0.2
    done
}

console_mark () {
    # console_mark: the number of lines in CONSOLE so far, for
    # console_since and wait_for_console
    if [ -f "$CONSOLE" ]; then
        wc -l < "$CONSOLE"
    else
        echo 0
    fi
}

console_since () {
    # console_since MARK: what CONSOLE has after its first MARK lines
    tail -n "+$(( $1 + 1 ))" "$CONSOLE" 2> /dev/null
}

show_failed_tests () {
    # show_failed_tests [MARK]: each self test that failed in CONSOLE,
    # after its first MARK lines, with what it wrote before its FAIL. The
    # screen that fail shows has only the end of the table, and CI keeps
    # no console, so this is where a failing test is named.
    console_since "${1:-0}" | tr -d '\r' \
        | grep -a -B 4 "FAIL$" | grep -a -v "^Test result:" \
        | sed 's/^/    /'
}

wait_for_console () {
    # wait_for_console TEXT SECONDS [MARK]: wait until TEXT is in CONSOLE,
    # after its first MARK lines if MARK is given
    deadline=$(( $(date +%s) + $2 ))
    while :; do
        console_since "${3:-0}" | grep -q -- "$1" && return 0
        check_panic
        [ "$(date +%s)" -lt "$deadline" ] || return 1
        sleep 1
    done
}

wait_for_prompt () {
    # wait_for_prompt SECONDS [MARK]: wait until the last line of CONSOLE,
    # after its first MARK lines, is petal's prompt with nothing typed
    # after it
    deadline=$(( $(date +%s) + $1 ))
    while :; do
        console_since "${2:-0}" | tail -n 1 | grep -q '^petal> *$' \
            && return 0
        check_panic
        [ "$(date +%s)" -lt "$deadline" ] || return 1
        sleep 1
    done
}

run_to_prompt () {
    # run_to_prompt COMMAND SECONDS: at petal's prompt, send COMMAND, and
    # wait until petal prompts again. Text typed while a command runs is
    # echoed at once, but its output comes after the next prompt, on the
    # prompt's own line, where a pattern anchored with ^ doesn't find it.
    wait_for_prompt "$2" || return 1
    # The prompt is the line after the last one ended; the command's
    # echo ends it, so the next prompt comes after it.
    prompt_line=$(( $(console_mark) + 1 ))
    send_line "$1"
    wait_for_prompt "$2" "$prompt_line"
}

answered=
answer_install () {
    # answer_install SCREEN: answer the install's questions (#456), each
    # once, when it is on the last line of SCREEN, a file of the screen's
    # text: the first user's name and password, the password again, the
    # time zone, which is left as UTC, so that the tests' times are the
    # same as before (#2161), and the enter that reboots the machine.
    # A line of only "?" is the cursor, which fb-text.py can't read, on
    # the line after the question. The kernel's "checkpoint: kernel
    # tables now have N pages" can come after the last question, and is
    # skipped too: on the last line, it hid "Press enter to reboot.", and
    # the install waited until the test gave up.
    last=$(grep -v -e '^ *$' -e '^ *? *$' -e '^checkpoint: ' "$1" | tail -1)
    case "$answered:$last" in
        :*"User name:"*)
            send_line "$first_user"
            answered=name ;;
        name:*"Password:"*)
            send_line "$first_password"
            answered=password ;;
        password:*"Password again:"*)
            send_line "$first_password"
            answered=again ;;
        again:*"Time zone [UTC]:"*)
            send_line ""
            answered=zone ;;
        again:*"Press enter to reboot."*|zone:*"Press enter to reboot."*)
            send_line ""
            answered=reboot ;;
    esac
}

check_install_test () {
    # check_install_test NAME: the install's run of the self test NAME
    # passed, and wasn't skipped. A failure's message can wrap, so a line
    # that doesn't say PASS is preferred, and only a line that says PASS
    # passes.
    line=$(grep -F "$1" "$CONSOLE" | sort -u | grep -v "PASS" | tail -1)
    [ -n "$line" ] || line=$(grep -F "$1" "$CONSOLE" | tail -1)
    echo "$line"
    case "$line" in
        *skipped*|"")
            ;;
        *PASS*)
            return 0
            ;;
    esac
    echo "FAIL: the install's $1 did not pass (see $WORK/install-console)"
    exit 1
}

install_rose () {
    # install_rose ISO [plain]: install Rose on a new disk, answering its
    # questions, and wait for the install to finish. With plain, it uses
    # the entry without the tests (#1009), as test-plain-install does: init
    # runs none of its tests and no holder is installed, so a test that
    # needs neither installs in half the time, and checks only that the
    # boot loader was written.
    [ -f "$1" ] || { echo "no install image: $1"; exit 2; }
    qemu-img create -f raw "$DISK" "${ROSE_TEST_DISK_SIZE:-6G}" > /dev/null

    start_qemu -boot d -drive file="$1",if=ide,index=1,media=cdrom

    # The test install is the last entry, and the text-only test install
    # the one above it (#1941). The plain installs are the two above
    # those, the text-only one first.
    if [ "${2:-}" = plain ]; then
        echo "Installing, without the tests"
        if [ -n "${ROSE_TEST_TEXT_ONLY:-}" ]; then
            choose_entry_from_bottom 2
        else
            choose_entry_from_bottom 3
        fi
    elif [ -n "${ROSE_TEST_TEXT_ONLY:-}" ]; then
        echo "Installing"
        choose_entry_from_bottom 1
    else
        echo "Installing"
        choose_last_entry
    fi

    # When the install is complete, the system restarts from the disk.
    # It says "install complete" on the screen first, but login can clear
    # the screen before the message is seen, so wait for the kernel's
    # restart in the serial log instead.
    wait_for_install "$install_seconds" || fail "the install did not finish"
    sleep 15
    stop_qemu
    if [ "${2:-}" = plain ]; then
        check_boot_loader
        cp "$CONSOLE" "$WORK/install-console"
    else
        check_install
    fi
}

check_boot_loader () {
    # check_boot_loader: restore says FAIL when it couldn't write the boot
    # loader in full, and the disk won't boot. The install carries on, so
    # this is the place to catch it, not the boot from the disk.
    if grep -a "^restore: FAIL" "$CONSOLE"; then
        echo "FAIL: the install did not write the boot loader"
        exit 1
    fi
}

check_install () {
    # check_install: check what the install's tests wrote to CONSOLE and
    # the serial log. test-bochs, which installs under Bochs, checks the
    # same (#1159).

    check_boot_loader

    # The next boot overwrites the console, so keep the install's (#982).
    cp "$CONSOLE" "$WORK/install-console"

    # Init's own tests run during the install, and report on the console.
    if grep -q -e ": FAIL" -e "test failed" "$CONSOLE"
    then
        grep -e ": FAIL" -e "test failed" "$CONSOLE" \
            | sort -u
        echo "FAIL: one of init's tests failed"
        exit 1
    fi
    echo "init's derive, swap and hand over tests: $(sort -u "$CONSOLE" \
        | grep -c ': ok') of their checks seen ok"

    # Init's DMA test (#291) must have mapped its pages and checked them,
    # and not only been refused.
    grep -q "dma test: mapped pages hold what was written: ok" "$CONSOLE" \
        || { echo "FAIL: init's DMA test did not check its pages"; exit 1; }

    # Init's ports test (#2378): a port's reader and its writer can be
    # different programs, as the console and serial-input are for COM2.
    grep -q "ports test: write of the same port granted to another owner: ok" "$CONSOLE" \
        || { echo "FAIL: init's ports test did not share a port by direction"; exit 1; }

    # Init's PCI test (#292) must have found the IDE controller's BARs.
    grep -q "pci test: BAR 4 is 16 I/O ports: ok" "$CONSOLE" \
        || { echo "FAIL: init's PCI test did not decode a BAR"; exit 1; }
    grep -q "pci test: device register written back unchanged (#1966): ok" \
        "$CONSOLE" \
        || { echo "FAIL: init's PCI test did not write a register"; exit 1; }

    # The card's driver's test (#295, #1760) must have had two ARP
    # replies from QEMU's gateway. The second shows that the card's
    # interrupt line, which the kernel masks, was unmasked by the
    # acknowledge.
    if [ "$NETWORK_CARD" != none ]; then
        grep -q "$card_test test: ARP reply from 10.0.2.2: ok" "$CONSOLE" \
            || { echo "FAIL: the $card_test driver had no ARP reply"; exit 1; }
        grep -q "$card_test test: another reply after the acknowledge: ok" \
            "$CONSOLE" \
            || { echo "FAIL: the $card_test driver's interrupt was not unmasked"; exit 1; }

        # net (#296) must have taken QEMU's address and resolved the
        # gateway's Ethernet address with ARP. Both card drivers are
        # installed, and only one has a card, so this also says that the
        # installer gave net that one's Network_Device (#1760).
        grep -q "net test: gateway 10.0.2.2 is at [0-9a-f:]*: ok" "$CONSOLE" \
            || { echo "FAIL: net did not resolve the gateway"; exit 1; }

        # usb-uhci's first controller shares the card's interrupt line
        # (#1965). The kernel says which vector each process registered:
        # the controller's has to be the card's, or the line isn't
        # shared. The network tests above passing says that usb-uhci
        # acknowledged the card's interrupts too.
        card_irq=$(grep -a "/$card_process\[.*added handler for irq" \
                       "$WORK/serial" | sed 's/.*for irq \([0-9]*\).*/\1/' \
                       | head -1)
        uhci_irq=$(grep -a "/usb-uhci\[.*added handler for irq" \
                       "$WORK/serial" | sed 's/.*for irq \([0-9]*\).*/\1/' \
                       | head -1)
        uhci_irq_2=$(grep -a "/usb-uhci\[.*added handler for irq" \
                         "$WORK/serial" | sed 's/.*for irq \([0-9]*\).*/\1/' \
                         | sed -n 2p)
        echo "The network card's interrupt is vector ${card_irq:-none}, the first UHCI controller's ${uhci_irq:-none}, the second's ${uhci_irq_2:-none}"
        [ -n "$card_irq" ] && [ "$card_irq" = "$uhci_irq" ] \
            || { echo "FAIL: usb-uhci does not share the network card's interrupt line"; exit 1; }

        # The second controller is on a line of its own, so usb-uhci has
        # handlers on two lines, and an interrupt on one can arrive while
        # the other's waits for usb-uhci to receive. Each has to reach
        # it, or its line stays masked, and its controller's devices stop
        # (#2016).
        [ -n "$uhci_irq_2" ] && [ "$uhci_irq_2" != "$uhci_irq" ] \
            || { echo "FAIL: usb-uhci's controllers are not on two interrupt lines"; exit 1; }
    fi

    # usb-uhci (#1778) asks for four controllers, and its console is cap
    # 28, after the 25 caps of its requests (#1778): it answers only if
    # every slot was kept, and the slots of the controllers that the
    # machine doesn't have stayed empty (#1983). QEMU's machine has two,
    # with a keyboard and a mouse on the first and a stick on the second,
    # which usb-uhci has to have set up. Bochs has none.
    grep -a "usb-uhci:" "$CONSOLE"
    if [ "$NETWORK_CARD" != none ]; then
        grep -q "usb-uhci: 2 UHCI controllers" "$CONSOLE" \
            || { echo "FAIL: usb-uhci did not find both UHCI controllers"; exit 1; }
        grep -q "usb-uhci: controller 0 port 1: device 0627:0001 .*: class 3 subclass 1 protocol 1" "$CONSOLE" \
            || { echo "FAIL: usb-uhci did not set up the USB keyboard"; exit 1; }
        grep -q "usb-uhci: controller 0 port 2: device 0627:0001 .*: class 3 subclass 1 protocol 2" "$CONSOLE" \
            || { echo "FAIL: usb-uhci did not set up the USB mouse"; exit 1; }
        grep -q "usb-uhci: controller 1 port 1: device 46f4:0001 .*: class 8 subclass 6 protocol 80" "$CONSOLE" \
            || { echo "FAIL: usb-uhci did not set up the USB stick"; exit 1; }
        grep -q "usb-uhci: controller 0: its first interrupt" "$CONSOLE" \
            || { echo "FAIL: usb-uhci had no interrupt from its first controller"; exit 1; }
        grep -q "usb-uhci: controller 1: its first interrupt" "$CONSOLE" \
            || { echo "FAIL: usb-uhci had no interrupt from its second controller"; exit 1; }

        # usb (#2012) offers the keyboard and the mouse to usb-hid, which
        # puts each in the boot protocol, adds a source to input for it,
        # and polls its interrupt endpoint (#1779), and the stick to
        # usb-storage, which serves it as a block array (#1780).
        # block_probe, the tests' user of the block arrays, reads the
        # pattern that start_qemu wrote into the stick's image, and writes,
        # flushes and reads back another, which is in the image once QEMU
        # has stopped.
        grep -a "usb: \|usb-hid:\|usb-storage:\|block_probe:" "$CONSOLE"
        wait_for_console "block_probe: block array .*: wrote, flushed and read back 64 KiB: ok" 30 \
            || { echo "FAIL: block_probe did not write the USB stick through its block array"; exit 1; }
        grep -q "usb-storage: stick 46f4:0001: QEMU QEMU HARDDISK, 2048 blocks of 512 bytes: block array [0-9]*: ok" "$CONSOLE" \
            || { echo "FAIL: usb-storage did not serve the USB stick"; exit 1; }
        grep -q "block_probe: block array .*: read the test pattern: ok" "$CONSOLE" \
            || { echo "FAIL: block_probe did not read the test pattern from the USB stick"; exit 1; }
        grep -q "block_probe: block array .*: a read past its end fails: ok" "$CONSOLE" \
            || { echo "FAIL: a read past the USB stick's last block did not fail"; exit 1; }
        python3 "$HERE/usb-stick-pattern" check "$WORK/usb-stick" \
            || { echo "FAIL: what block_probe wrote is not in the USB stick's image"; exit 1; }
        for device in keyboard mouse; do
            wait_for_console "usb-hid: $device 0627:0001: an input source, polling endpoint 8.: ok" 30 \
                || { echo "FAIL: usb-hid did not set up the USB $device"; exit 1; }
        done
        [ "$(grep -c "usb: controller 1 interface .*: handler . took it" "$CONSOLE")" -eq 3 ] \
            || { echo "FAIL: usb did not give usb-hid and usb-storage the three interfaces"; exit 1; }

        # usb never calls a class process (#2012): usb-storage registers a
        # second handler while it has an offer to take, with self-tests,
        # and usb answers.
        grep -q "usb-storage: registered another handler with an offer pending: ok" "$CONSOLE" \
            && grep -q "usb: handler .: class 8 subclass 6 protocol any" "$CONSOLE" \
            || { echo "FAIL: usb-storage could not register while it had an offer to take"; exit 1; }
    else
        grep -q "usb-uhci: no UHCI controllers" "$CONSOLE" \
            || { echo "FAIL: usb-uhci did not say that there is no UHCI controller"; exit 1; }
    fi

    # mmio_probe (#1776) reads the OHCI controller's revision through a
    # pci-memory grant, an uncached range of the controller's memory BAR.
    # Bochs has no OHCI controller, and init refuses the probe's
    # requests.
    grep -a "mmio_probe" "$CONSOLE"
    if [ "$NETWORK_CARD" != none ]; then
        grep -q "mmio_probe test: HcRevision through pci-memory: ok" "$CONSOLE" \
            || { echo "FAIL: mmio_probe did not read the OHCI controller's registers"; exit 1; }
    else
        grep -q "mmio_probe: no OHCI controller" "$CONSOLE" \
            || { echo "FAIL: mmio_probe did not say that there is no OHCI controller"; exit 1; }
    fi

    # The kernel writes each swap of the swap test (ADR 0032, #862) to its
    # own log.
    grep -a "takes over from" "$WORK/serial" \
        || { echo "FAIL: init's swap test did not swap its probes"; exit 1; }

    # Init's page test fills more memory than the machine has, so mem drops
    # clean pages, and skips those of the buffer that the test holds in a
    # call (#972, #973). Its probes hold two and a half times MIN_MEMORY,
    # 240 MiB on i686, so with more than twice MIN_MEMORY nothing is dropped
    # and there is no pinned page to meet (#1690, #1769).
    if [ "$QEMU_MEMORY" -le $((MIN_MEMORY * 2)) ]; then
        grep -a "unmap refused" "$WORK/serial" | tail -1
        grep -a -q "unmap refused" "$WORK/serial" \
            || { echo "FAIL: init's page test did not meet a pinned page"; exit 1; }
    fi

    # The install's run of the self tests is the one that has the cap set
    # server, which petal doesn't give (#825).
    if grep -q "self tests failed" "$CONSOLE"; then
        echo "FAIL: the install's self tests failed"
        show_failed_tests
        exit 1
    fi
    check_install_test "Cap set test"

    # The test of Replaceable needs the cap set server too (#865), and the
    # tests of replacing a running server need mem's Replacer, which only
    # the install's run has: a process (#866), a file server with files
    # open (#867), a user server, a directory and auth (#831), and the
    # table of kinds (#1157).
    check_install_test "Replacement test"
    check_install_test "Replace process test"
    check_install_test "Replace file test"
    check_install_test "Replace user test"
    check_install_test "Replace directory test"
    check_install_test "Replace auth test"
    check_install_test "Replace kinds test"

    # The tests that need a bank of their own skip themselves in petal's
    # runs, so only the install's run checks them (#982).
    check_install_test "Shared segment test"
    check_install_test "Segment overlap test"
    check_install_test "Shared regions test"
    check_install_test "Region put limit test"
    check_install_test "Region reuse test"
    check_install_test "Bank dependent test"
    check_install_test "Bank limit test"
    check_install_test "Bank reuse test"
    check_install_test "Bank cap set test"

    # Init replaces the file that hold_file holds, which the restore then
    # checks (#867).
    grep "file replace test" "$CONSOLE" | tail -1
    grep -q "init: file replace test: PASS" "$CONSOLE" \
        || { echo "FAIL: init did not replace hold_file's file"; exit 1; }

    # Init replaces the user server and the home directory that
    # hold_home holds, which the restore then checks (#831).
    grep "user replace test" "$CONSOLE" | tail -1
    grep -q "init: user replace test: PASS" "$CONSOLE" \
        || { echo "FAIL: init did not replace hold_home's user"; exit 1; }

    # Init replaces auth once the first user is made, and checks the
    # login again; the restored system's login checks it too (#831).
    grep "auth replace test" "$CONSOLE" | tail -1
    grep -q "init: auth replace test: PASS" "$CONSOLE" \
        || { echo "FAIL: init did not replace auth"; exit 1; }

    # A retired version's launch caps launch the newest version (#902).
    grep "exec forward test" "$CONSOLE" | tail -1
    grep -q "init: exec forward test: PASS" "$CONSOLE" \
        || { echo "FAIL: init's exec forward test did not pass"; exit 1; }

    # Exec's Update copies an installed image's matching pages, at the
    # first page that differs and at the end of a shorter image (#1110).
    # Of init's five updates of copy_test, the first, second and fourth
    # are new versions; the third and fifth repeat the one before, which
    # exec finds the same only if it stored it page for page.
    grep "exec copy test" "$CONSOLE" | tail -1
    grep -q "init: exec copy test: PASS" "$CONSOLE" \
        || { echo "FAIL: init's exec copy test did not pass"; exit 1; }
    versions=$(grep -c "exec: new version of copy_test" "$CONSOLE")
    [ "$versions" -eq 3 ] \
        || { echo "FAIL: exec made $versions new versions of copy_test," \
                  "not 3"; exit 1; }

    # Exec retires a program by name, with no new version (#2075). Init
    # retires one, whose name is longer than 16 characters, while it
    # runs; exec frees its image only once the run has ended.
    grep "exec retire test" "$CONSOLE" | tail -3
    grep -q "init: exec retire test: PASS" "$CONSOLE" \
        || { echo "FAIL: init's exec retire test did not pass"; exit 1; }
    retired=$(grep -n "init: exec retire test: retired while running" \
                  "$CONSOLE" | head -1 | cut -d: -f1)
    freed=$(grep -n "^exec: freed [0-9]* pages of retire_test_with_a_name" \
                "$CONSOLE" | head -1 | cut -d: -f1)
    [ -n "$retired" ] && [ -n "$freed" ] && [ "$freed" -gt "$retired" ] \
        || { echo "FAIL: exec did not free the retired program once its" \
                  "run ended"; exit 1; }

    # Exec installs a program into a bank that its caller gives (#2076).
    # Init installs one into a bank of one page, which exec refuses, and
    # one into a bank with room, which it destroys while the program
    # runs: exec retires the program, and frees it once the run has
    # ended.
    grep "exec bank test" "$CONSOLE" | tail -3
    grep -q "init: exec bank test: PASS" "$CONSOLE" \
        || { echo "FAIL: init's exec bank test did not pass"; exit 1; }
    grep -q "^exec: no space in the bank for exec_bank_test" "$CONSOLE" \
        || { echo "FAIL: exec did not refuse a bank of one page"; exit 1; }
    gone=$(grep -n "^exec: the bank of exec_bank_test was destroyed" \
               "$CONSOLE" | head -1 | cut -d: -f1)
    freed=$(grep -n "^exec: freed [0-9]* pages of exec_bank_test from its" \
                "$CONSOLE" | head -1 | cut -d: -f1)
    [ -n "$gone" ] && [ -n "$freed" ] && [ "$freed" -gt "$gone" ] \
        || { echo "FAIL: exec did not retire the program whose bank went," \
                  "and free it once its run ended"; exit 1; }
}

wait_for_install () {
    # wait_for_install SECONDS: wait until the install has finished, which
    # is when the kernel restarts, answering its questions on the way.
    # What init's tests print is in CONSOLE (#904). SECONDS are on the
    # host's clock: each look at the screen takes seconds of its own, so
    # counting turns of the loop made 400 nearly an hour, past CI's limit
    # for the job, which then left no logs.
    deadline=$(( $(date +%s) + $1 ))
    answered=
    while [ "$(date +%s)" -lt "$deadline" ]; do
        screen > "$WORK/install-now.txt"
        answer_install "$WORK/install-now.txt"
        grep -q -- "kernel: restarting" "$WORK/serial" 2> /dev/null \
            && return 0
        check_panic
        sleep 1
    done
    return 1
}

# The sign-in page (ADR 0067, #1704), which login draws on trellis's
# sign-in surface when Rose is on the display: a test on a framebuffer sets
# sign_in_page=yes, and log_in and unlock then look for the page as well as
# the text prompts. Others never look, so they take no screen dumps for it.
# fb-count.py finds the page by its header's colour, in login.css. The
# field with the focus has a navy border (Rose.UI's default.css): the user
# name's on a new sign-in, and the password's on the lock page, which is
# the row below, so its border is further from the header.
sign_in_page=

page_shown () {
    # page_shown: true if the sign-in page is on the screen
    [ -n "$sign_in_page" ] || return 1
    set -- $(python3 "$HERE/fb-count.py" "$MONITOR" 47 62 93)
    [ "${1:-0}" -gt 500 ]
}

page_locked () {
    # page_locked: true if the page on the screen is the lock page, whose
    # user name is given, and whose focus is on the password
    set -- $(python3 "$HERE/fb-count.py" "$MONITOR" 47 62 93 --centre)
    header_row=${3:-0}
    set -- $(python3 "$HERE/fb-count.py" "$MONITOR" 0 0 128 --centre)
    [ "${1:-0}" -gt 0 ] && [ $(( ${3:-0} - header_row )) -gt 74 ]
}

wait_for_page () {
    # wait_for_page SECONDS: wait until the sign-in page is on the screen
    deadline=$(( $(date +%s) + $1 ))
    while :; do
        page_shown && return 0
        check_panic
        [ "$(date +%s)" -lt "$deadline" ] || return 1
        sleep 1
    done
}

wait_for_page_gone () {
    # wait_for_page_gone SECONDS: wait until the sign-in page has gone
    deadline=$(( $(date +%s) + $1 ))
    while page_shown; do
        check_panic
        [ "$(date +%s)" -lt "$deadline" ] || return 1
        sleep 1
    done
}

sign_in_on_page () {
    # sign_in_on_page: on the sign-in page, sign in as the first user: the
    # user name, Tab, the password and Return, or on the lock page only the
    # password; then wait until the page has gone. The display drops no
    # keys while it is locked, so they are typed at once.
    if page_locked; then
        type_text "$first_password
"
    else
        type_text "$first_user"
        monitor "sendkey tab"
        sleep 1
        type_text "$first_password
"
    fi
    wait_for_page_gone 60 || fail "the sign-in page stayed after the password"
}

unlock () {
    # unlock: at the lock prompt that a restored session shows (ADR 0018,
    # #507), give the first user's password, and wait until the prompt has
    # gone and the session's screen is back. The console drops whatever was
    # typed before the unlock (#523), so a test types nothing more until
    # then. The prompt is matched without its first word, which trellis's
    # pointer can cover. On the display, the lock is the sign-in page's.
    deadline=$(( $(date +%s) + 200 ))
    while :; do
        if page_shown; then
            sign_in_on_page
            return
        fi
        screen | grep -q "console is locked" && break
        check_panic
        [ "$(date +%s)" -lt "$deadline" ] || fail "no lock prompt"
        sleep 1
    done
    wait_for "password:" 20 || fail "no password prompt at the lock"
    send_line "$first_password"
    deadline=$(( $(date +%s) + 60 ))
    while screen | grep -q "console is locked"; do
        [ "$(date +%s)" -lt "$deadline" ] \
            || fail "the password did not unlock the console"
        sleep 1
    done
}

log_in () {
    # Log in as the first user, at the login prompt of a boot from the
    # disk. A boot that restores a session shows the lock prompt instead
    # (#507), and the user is still logged in: unlock it. On the display,
    # both are the sign-in page (ADR 0067).
    deadline=$(( $(date +%s) + 200 ))
    while :; do
        if page_shown; then
            # Signing in on the display opens no terminal (#1715), so
            # there is no prompt to wait for: the page going is the sign
            # in, and the session's windows can open once it has gone.
            sign_in_on_page
            sleep 3
            return
        fi
        screen | grep -q "login:\|console is locked" && break
        check_panic
        [ "$(date +%s)" -lt "$deadline" ] || fail "no login prompt"
        sleep 1
    done
    if screen | grep -q "console is locked"; then
        unlock
        # The session's screen comes back as it was, with all that was
        # printed on it since, while it was locked as well: each restore
        # adds usb-uhci's devices and the hold tests' lines, and after a
        # few boots they have pushed petal's prompt off the top (#2051).
        # Ask for a new one, as a person would.
        sleep 1
        press ret
        wait_for "petal>" 60 || fail "the unlocked session has no prompt"
        return
    fi
    send_line "$first_user"
    wait_for "password:" 20 || fail "no password prompt"
    send_line "$first_password"
    wait_for "petal>" 60 || fail "could not log in"
}

check_keytest () {
    # Run keytest at the petal prompt, which turns line editing off and
    # draws at the corners and the centre of the screen, move its @ with
    # the arrow keys, and check what it drew (#734). Then quit, and check
    # that line editing is back on: petal's command line is echoed again.
    type_text "keytest
"
    wait_for "keytest [0-9]" 30 || fail "keytest did not start"
    for key in up up left; do
        press $key
    done
    sleep 3
    screen > "$WORK/keytest.txt"
    python3 "$HERE/check-keytest.py" "$WORK/keytest.txt" Left -1 -2 \
        || fail "keytest did not draw what it should"
    type_text "q"
    sleep 3
    type_text "echo editing
"
    wait_for "> echo editing" 20 || fail "line editing is not back on"
}

check_line_editor () {
    # Edit lines with the terminal front end (#1554, ADR 0063), through
    # line_editor_test, whose interpreter knows apple, applet, banana and
    # docs: complete one match, list several on a second Tab, delete a
    # word with Ctrl-W, throw a line away with Ctrl-C, and end with
    # Ctrl-D. Then check that line editing is back on at petal's prompt.
    type_text "line_editor_test
"
    wait_for "^line>" 30 || fail "line_editor_test did not start"
    type_text "ba"
    press tab
    type_text "
"
    wait_for "^ran banana" 20 || fail "Tab did not complete one match"
    type_text "app"
    press tab
    press tab
    wait_for "^apple  *applet" 20 || fail "a second Tab did not list"
    press ctrl-u
    type_text "one two"
    press ctrl-w
    type_text "three
"
    wait_for "^ran one three" 20 || fail "Ctrl-U or Ctrl-W did not edit"
    type_text "abc"
    press ctrl-c
    wait_for "^line> abc^C" 20 || fail "Ctrl-C did not throw the line away"
    press ctrl-d
    sleep 3
    type_text "echo edited
"
    wait_for "> echo edited" 20 || fail "line editing is not back on"
}

check_kilo () {
    # Edit a new file with kilo (#735): type a line, save it with Ctrl-S,
    # quit with Ctrl-Q, and check the file with cat. Then add a second
    # line and save again. Then type at the start of the file and quit
    # without saving, which takes Ctrl-Q four times, and check that the
    # change was dropped (ADR 0026). Ctrl-C on the way does nothing, since
    # kilo ignores Interrupt (#1579, #1663): the edit goes on.
    type_text "kilo notes
"
    wait_for "HELP: Ctrl-S" 30 || fail "kilo did not start"
    type_text "hello from kilo"
    press ctrl-s
    wait_for "16 bytes written" 20 || fail "kilo did not save"
    press ctrl-q
    sleep 3
    type_text "cat notes
"
    wait_for "^hello from kilo" 20 || fail "cat did not show what kilo saved"

    type_text "kilo notes
"
    wait_for "kilo - 1 lines" 30 || fail "kilo did not read the file"
    press ctrl-c
    sleep 2
    press down
    type_text "second line"
    press ctrl-s
    wait_for "28 bytes written" 20 || fail "kilo did not save a second line"
    press ctrl-q
    sleep 3
    type_text "cat notes
"
    wait_for "^second line" 20 || fail "cat did not show the second line"

    type_text "kilo notes
"
    wait_for "kilo - 2 lines" 30 || fail "kilo did not read both lines"
    type_text "dropped"
    wait_for "(modified)" 20 || fail "kilo did not mark the change"
    for i in 1 2 3 4; do
        press ctrl-q
        sleep 1
    done
    sleep 3
    type_text "cat notes
"
    wait_for "^second line" 20 || fail "cat did not show the file after kilo"
    screen | grep -q "dropped" && fail "kilo saved a change it should drop"
    screen | grep -q "^hello from kilo" \
        || fail "the file lost its first line"
}
