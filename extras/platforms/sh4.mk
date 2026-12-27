# headers
$(eval $(call arch-header-template,SH4, sh4,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,SH4,glibc,sh-sh4-glibc,sh4-buildroot-linux-gnu,qemu-sh4))
$(eval $(call arch-libc-template,SH4,musl,sh-sh4-musl,sh4-buildroot-linux-musl,qemu-sh4))
$(eval $(call arch-libc-template,SH4,uclibc,sh-sh4-uclibc,sh4-buildroot-linux-uclibc,qemu-sh4))
