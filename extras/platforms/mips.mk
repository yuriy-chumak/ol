# headers
$(eval $(call arch-header-template,MIPS, mips,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,MIPS,glibc,mips32-glibc,mips-buildroot-linux-gnu,qemu-mips))
$(eval $(call arch-libc-template,MIPS,musl,mips32-musl,mips-buildroot-linux-musl,qemu-mips))
$(eval $(call arch-libc-template,MIPS,uclibc,mips32-uclibc,mips-buildroot-linux-uclibc,qemu-mips))

