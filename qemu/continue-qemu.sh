#!/bin/sh
# Boot Rose from hd0, with no install media (#322).  The disk is
# images/$ARCH/rose-hd0.img, and serial output goes to logs/qemu-port-1.txt.
# The guest has a virtio network card on QEMU's user-mode network, as
# init-qemu.sh gives it (#293).
# The CPU is QEMU's max model, which has RDRAND, so that net's ports, DNS
# query ids and TCP sequence numbers can't be guessed (#1260).
. "$(dirname "$0")/../scripts/arch.sh"
"$QEMU_SYSTEM" -m 64 -cpu max -serial file:logs/qemu-port-1.txt \
    -netdev user,id=net0 -device virtio-net-pci,netdev=net0 \
    -drive file=images/$ARCH/rose-hd0.img,index=0,if=ide,format=raw
