# headers
$(eval $(call arch-header-template,RISCV64, riscv64,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,RISCV64,glibc,riscv64-lp64d-glibc,riscv64-buildroot-linux-gnu,qemu-riscv64))
$(eval $(call arch-libc-template,RISCV64,musl,riscv64-lp64d-musl,riscv64-buildroot-linux-musl,qemu-riscv64))
$(eval $(call arch-libc-template,RISCV64,uclibc,riscv64-lp64d-uclibc,riscv64-buildroot-linux-uclibc,qemu-riscv64))
