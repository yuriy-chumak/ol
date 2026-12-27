# headers
$(eval $(call arch-header-template,SPARC64,sparc64,glibc))

# tests
$(eval $(call arch-libc-template,SPARC64,glibc,sparc64-glibc,sparc64-buildroot-linux-gnu,qemu-sparc64))
