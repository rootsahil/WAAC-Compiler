./compile "$1"
filename=$(basename "$1" .wacc)
aarch64-linux-gnu-gcc -o "$filename.out" -z noexecstack -march=armv8-a "$filename.s"
qemu-aarch64 -L /usr/aarch64-linux-gnu/ "$filename.out"

exit $?