# headers
$(eval $(call arch-header-template,PPC64LE, powerpc64le,glibc musl))

# tests
$(eval $(call arch-libc-template,PPC64LE,glibc,powerpc64le-power8-glibc,powerpc64le-buildroot-linux-gnu,qemu-ppc64le -cpu power8))
$(eval $(call arch-libc-template,PPC64LE,musl,powerpc64le-power8-musl,powerpc64le-buildroot-linux-musl,qemu-ppc64le -cpu power8))
