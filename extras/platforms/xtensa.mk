# headers
$(eval $(call arch-header-template,XTENSA, xtensa,uclibc))

# tests
$(eval $(call arch-libc-template,XTENSA,xtensa,xtensa-lx60-uclibc,xtensa-buildroot-linux-uclibc,qemu-xtensa))
