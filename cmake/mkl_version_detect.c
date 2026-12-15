#include <stdio.h>
#include <stdlib.h>
#include "mkl.h"

int main(void)
  {
    MKLVersion Version;
    mkl_get_version(&Version);
    printf("%d.%d",Version.MajorVersion, Version.MinorVersion);
    return 0;
  }

