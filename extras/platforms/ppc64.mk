# headers
$(eval $(call arch-header-template,PPC64, powerpc64,glibc musl))

# tests
$(eval $(call arch-libc-template,PPC64,glibc,powerpc64-power8-glibc,powerpc64-buildroot-linux-gnu,qemu-ppc64 -cpu power8))
$(eval $(call arch-libc-template,PPC64,musl,powerpc64-power8-musl,powerpc64-buildroot-linux-musl,qemu-ppc64 -cpu power8))
