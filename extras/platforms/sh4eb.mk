# headers
$(eval $(call arch-header-template,SH4AEB, sh4aeb,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,SH4AEB,glibc,sh-sh4aeb-glibc,sh4aeb-buildroot-linux-gnu,qemu-sh4eb))
$(eval $(call arch-libc-template,SH4AEB,musl,sh-sh4aeb-musl,sh4aeb-buildroot-linux-musl,qemu-sh4eb))
$(eval $(call arch-libc-template,SH4AEB,uclibc,sh-sh4aeb-uclibc,sh4aeb-buildroot-linux-uclibc,qemu-sh4eb))
