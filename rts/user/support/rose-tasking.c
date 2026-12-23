/* What GNAT's tasking run-time system asks of the C library (#363). On
   Linux these are in GNAT's init.c, adaint.c and cio.c. */

/* The state that pragma Interrupt_State gave an interrupt: 'n' for none.
   Rose has no interrupts in a process (System.Interrupt_Management), and
   System.Tasking.Stages asks only about the one that aborts a task. */

char
__gnat_get_interrupt_state (int interrupt)
{
  (void) interrupt;
  return 'n';
}

/* A process runs on one processor (System.Multiprocessors). */

int
__gnat_number_of_cpus (void)
{
  return 1;
}

/* System.IO's output, which System.Stack_Usage reports with, when the
   binder asks it to measure the tasks' stacks. Rose's standard output is a
   stream that a program opens through its roles, which this can't reach, so
   the report is dropped, but for put_char_stderr, which Rose.CRTL
   supplies. */

void
put_char (int c)
{
  (void) c;
}

void
put_int (int x)
{
  (void) x;
}

void
put_int_stderr (int x)
{
  (void) x;
}

/* System.Tasking.Stages installs a structured exception handler in each
   task on Windows; there is none to install here. */

void
__gnat_install_SEH_handler (void *eh)
{
  (void) eh;
}

/* System.Stack_Usage reads GNAT_STACK_LIMIT from the environment, which a
   Rose process doesn't have (its arguments come with its launch). */

char *
getenv (const char *name)
{
  (void) name;
  return 0;
}

int
atoi (const char *s)
{
  int sign = 1;
  int n = 0;

  while (*s == ' ' || *s == '\t')
    s++;
  if (*s == '-' || *s == '+')
    {
      if (*s == '-')
        sign = -1;
      s++;
    }
  while (*s >= '0' && *s <= '9')
    n = n * 10 + (*s++ - '0');
  return sign * n;
}

/* System.CRTL's read and write, which System.Stack_Usage's closure brings
   in. A Rose process has no file descriptors: its streams are caps. */

int
read (int fd, void *buffer, int count)
{
  (void) fd;
  (void) buffer;
  (void) count;
  return -1;
}

int
write (int fd, const void *buffer, int count)
{
  (void) fd;
  (void) buffer;
  (void) count;
  return -1;
}
