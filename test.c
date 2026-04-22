#include <stdio.h>
#include <sys/stat.h>
#include <stdlib.h>

#include <stdio.h>

int *foo();
int main()
{
  int *result = foo();
  printf("Number : %d\n", *result);
  return 0;
}

int *foo()
{
  int x = 5;
  return &x;
}
