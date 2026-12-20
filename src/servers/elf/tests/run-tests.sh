#!/bin/sh
# The tests of the elf server's reading of an image (#1763): build images
# of both classes with the host's gcc, some of which the reader has to
# refuse, and run build/test_elf on them. Run from this directory, after
# gprbuild -P elf_tests.gpr: "make test-elf" at the top does both.
set -e
out=build/images
rm -rf $out && mkdir -p $out
printf 'void _start (void) { for (;;) ; }\n' > $out/start.c

image () {
    # image NAME FLAGS...: a static program that is only _start
    name=$1; shift
    gcc -nostdlib -static -no-pie -ffreestanding -fno-pic -O2 "$@" \
        -o $out/$name $out/start.c
}

image elf32 -m32
image elf64 -m64
# Linked above 4 GB, and into the stack's place below it: the segments
# are outside the process's layout (ADR 0069, decision 2).
image above-4gb -m64 -Wl,-Ttext-segment=0x100000000
image in-stack -m32 -Wl,-Ttext-segment=0xE0000000
# Cut short: no room for the file header, and the program headers past
# the end.
head -c 40 $out/elf64 > $out/short
head -c 80 $out/elf64 > $out/no-program-headers

./build/test_elf \
    $out/elf32 load \
    $out/elf64 load \
    $out/above-4gb refuse \
    $out/in-stack refuse \
    $out/short refuse \
    $out/no-program-headers refuse
