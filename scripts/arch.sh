# The architecture that Rose is built for (#1790, ADR 0069), for the
# scripts: ARCH from the environment, i686 by default, and what follows
# from it.  Source it; it sets ARCH and QEMU_SYSTEM.

ARCH=${ARCH:-i686}

case "$ARCH" in
    i686) QEMU_SYSTEM=qemu-system-i386 ;;
    x86_64) QEMU_SYSTEM=qemu-system-x86_64 ;;
    *)
        echo "unknown ARCH $ARCH" >&2
        exit 2
        ;;
esac
