#define _GNU_SOURCE 1

#include <config.h>
#include <errno.h>
#include <stddef.h>
#include <sys/uio.h>
#include <unistd.h>

int main(int argc, char **argv)
{
#ifdef HAVE_PROCESS_VM_READV
   errno = 0;
   process_vm_readv(getpid(), NULL, 0, NULL, 0, 0);
   if (errno == ENOSYS)
      return 1;
#endif
#ifdef HAVE_PROCESS_VM_WRITEV
   errno = 0;
   process_vm_writev(getpid(), NULL, 0, NULL, 0, 0);
   if (errno == ENOSYS)
      return 1;
#endif
   return 0;
}
