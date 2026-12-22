/* things normally by the C standard library, which we don't use
 * directly, but GNAT does */

/* The length is size_t, 32 bits on i686 and 64 on x86_64 (#1764). */
typedef __SIZE_TYPE__ size_t;

int
memcmp(const void *a, const void *b, size_t n)
{
    const unsigned char *p = a;
    const unsigned char *q = b;
    unsigned char u1, u2;

    for ( ; n-- ; p++, q++) {
	u1 = *p;
	u2 = *q;
	if ( u1 != u2) {
	    return u1 - u2;
	}
    }
    return 0;
}

void *
memcpy(void *dest, const void *src, size_t n)
{
  char *d=(char*)dest;
  const char *s=(const char*)src;
  while(n--)
  {
    *d++ = *s++;
  }
  return dest;
}

void *
memset(void *dest, int c, size_t n)
{
  char *d=(char*)dest;
  while(n--)
  {
    *d++ = c;
  }
  return dest;
}

void *
memmove(void *dest, const void *src, size_t n)
{
  char *d=(char*)dest;
  const char *s=(const char*)src;

  /* When dest overlaps the end of src, copy from the end, so that each
     byte is read before it is overwritten (#462). */

  if (d > s && d < s + n)
  {
    d += n;
    s += n;
    while(n--)
    {
      *--d = *--s;
    }
  }
  else
  {
    while(n--)
    {
      *d++ = *s++;
    }
  }
  return dest;
}

void
gnat_last_chance_handler(void)
{
}
