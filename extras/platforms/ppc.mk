# headers
$(eval $(call arch-header-template,PPC, powerpc,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,PPC,glibc,powerpc-e300c3-glibc,powerpc-buildroot-linux-gnu,qemu-ppc -cpu e300c3))
$(eval $(call arch-libc-template,PPC,musl,powerpc-e300c3-musl,powerpc-buildroot-linux-musl,qemu-ppc -cpu e300c3))
$(eval $(call arch-libc-template,PPC,uclibc,powerpc-e300c3-uclibc,powerpc-buildroot-linux-uclibc,qemu-ppc -cpu e300c3))
