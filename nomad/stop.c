#include <signal.h>

void mystop_(void)
{
	raise(SIGSTOP);
}
