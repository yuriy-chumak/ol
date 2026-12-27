# headers
$(eval $(call arch-header-template,S390X, s390x,glibc musl))

# tests
$(eval $(call arch-libc-template,S390X,glibc,s390x-z13-glibc,s390x-buildroot-linux-gnu,qemu-s390x))
$(eval $(call arch-libc-template,S390X,musl,s390x-z13-musl,s390x-buildroot-linux-musl,qemu-s390x))
