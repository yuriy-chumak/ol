# headers
$(eval $(call arch-header-template,AARCH64BE, aarch64be,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,AARCH64BE,glibc,aarch64be-glibc,aarch64_be-buildroot-linux-gnu,qemu-aarch64_be))
$(eval $(call arch-libc-template,AARCH64BE,musl,aarch64be-musl,aarch64_be-buildroot-linux-musl,qemu-aarch64_be))
$(eval $(call arch-libc-template,AARCH64BE,uclibc,aarch64be-uclibc,aarch64_be-buildroot-linux-uclibc,qemu-aarch64_be))
