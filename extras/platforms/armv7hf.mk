# headers
$(eval $(call arch-header-template,ARMV7HF, armv7hf,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,ARMV7HF,glibc,armv7-eabihf-glibc,arm-buildroot-linux-gnueabihf,qemu-armhf -cpu cortex-a15))
$(eval $(call arch-libc-template,ARMV7HF,musl,armv7-eabihf-musl,arm-buildroot-linux-musleabihf,qemu-armhf -cpu cortex-a15))
$(eval $(call arch-libc-template,ARMV7HF,uclibc,armv7-eabihf-uclibc,arm-buildroot-linux-uclibcgnueabihf,qemu-armhf -cpu cortex-a15))
