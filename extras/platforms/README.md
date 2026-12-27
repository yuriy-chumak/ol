# Testing Platforms

## i386/x86_64

Tier1 testing for 32-bit and 64-bit.

## arm/aarch64

Tier1 testing for 32-bit and 64-bit.


sudo apt install debootstrap
sudo debootstrap bookworm /opt/Debian/bookworm http://deb.debian.org/debian

sudo chroot /opt/mips apt update
sudo chroot /opt/mips apt install -y gcc-mips-linux-gnu libc6-dev-mips-cross

---
qemu-aarch64            (glibc, musl, uclibc)      tier 1
qemu-aarch64_be         (glibc, musl, uclibc)      tier ?
qemu-alpha              --
qemu-amd64              -> qemu-x86_64
qemu-arm                (glibc, musl, uclibc)      tier 1
qemu-arm64              -> qemu-aarch64
qemu-armeb              
qemu-armel              -> qemu-arm
qemu-armhf              -> qemu-arm
qemu-hexagon            
qemu-hppa               
qemu-i386               
qemu-img                
qemu-io                 
qemu-loong64            
qemu-loongarch64        -> qemu-loongarch64
qemu-m68k               
qemu-microblaze         
qemu-microblazeel       
qemu-mips               
qemu-mips64             
qemu-mips64el           
qemu-mipsel             
qemu-mipsn32            
qemu-mipsn32el          
qemu-nbd                
qemu-or1k               
qemu-powerpc            -> qemu-ppc
qemu-ppc                
qemu-ppc64              
qemu-ppc64el            -> qemu-ppc64le
qemu-ppc64le            
qemu-pr-helper          
qemu-riscv32            
qemu-riscv64            
qemu-s390x              
qemu-sh4                
qemu-sh4eb              
qemu-sparc              
qemu-sparc32plus        
qemu-sparc64            
qemu-storage-daemon     
qemu-vmsr-helper        
qemu-x86_64             
qemu-xtensa             
qemu-xtensaeb           
