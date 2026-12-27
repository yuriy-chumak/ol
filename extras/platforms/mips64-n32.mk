# headers
$(eval $(call arch-header-template,MIPS64N32, mips64-n32,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,MIPS64N32,glibc,mips64-n32-glibc,mips64-buildroot-linux-gnu,qemu-mipsn32 -cpu 5KEf))
$(eval $(call arch-libc-template,MIPS64N32,musl,mips64-n32-musl,mips64-buildroot-linux-musl,qemu-mipsn32 -cpu 5KEf))
$(eval $(call arch-libc-template,MIPS64N32,uclibc,mips64-n32-uclibc,mips64-buildroot-linux-uclibc,qemu-mipsn32 -cpu 5KEf))
