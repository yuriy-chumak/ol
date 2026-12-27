# headers
$(eval $(call arch-header-template,AARCH64, aarch64,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,AARCH64,glibc,aarch64-glibc,aarch64-buildroot-linux-gnu,qemu-aarch64))
$(eval $(call arch-libc-template,AARCH64,musl,aarch64-musl,aarch64-buildroot-linux-musl,qemu-aarch64))
$(eval $(call arch-libc-template,AARCH64,uclibc,aarch64-uclibc,aarch64-buildroot-linux-uclibc,qemu-aarch64))
