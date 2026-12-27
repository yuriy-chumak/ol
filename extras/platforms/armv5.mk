# headers
$(eval $(call arch-header-template,ARMV5, armv5,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,ARMV5,glibc,armv5-eabi-glibc,arm-buildroot-linux-gnueabi,qemu-arm -cpu arm926))
$(eval $(call arch-libc-template,ARMV5,musl,armv5-eabi-musl,arm-buildroot-linux-musleabi,qemu-arm -cpu arm926))
$(eval $(call arch-libc-template,ARMV5,uclibc,armv5-eabi-uclibc,arm-buildroot-linux-uclibcgnueabi,qemu-arm -cpu arm926))
