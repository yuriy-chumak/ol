# headers
$(eval $(call arch-header-template,RISCV32, riscv32,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,RISCV32,glibc,riscv32-ilp32d-glibc,riscv32-buildroot-linux-gnu,qemu-riscv32))
$(eval $(call arch-libc-template,RISCV32,musl,riscv32-ilp32d-musl,riscv32-buildroot-linux-musl,qemu-riscv32))
$(eval $(call arch-libc-template,RISCV32,uclibc,riscv32-ilp32d-uclibc,riscv32-buildroot-linux-uclibc,qemu-riscv32))
