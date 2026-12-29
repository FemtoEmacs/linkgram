
#include "link-includes.h"
#include <stdbool.h>
/* lg-rand.c -- rand_r(), the same on every system (linkgram).
 *
 * When a sentence has more linkages than the linkage limit, Link Grammar
 * examines a random sample of them (extract-links.c), seeded the same way
 * each time, with the C library's rand_r().  But rand_r() is not the same
 * function on every system: glibc's and macOS's give different numbers, so
 * a sentence could be accepted on Linux and rejected on macOS.  The Makefile
 * compiles Link Grammar with -Drand_r=lg_rand_r, and this is glibc's
 * algorithm (stdlib/rand_r.c), so every system samples as glibc does. */

static int lg_rand_c(unsigned int *seed)
{
	unsigned int next = *seed;
	int result;

	next *= 1103515245;
	next += 12345;
	result = (unsigned int) (next / 65536) % 2048;

	next *= 1103515245;
	next += 12345;
	result <<= 10;
	result ^= (unsigned int) (next / 65536) % 1024;

	next *= 1103515245;
	next += 12345;
	result <<= 10;
	result ^= (unsigned int) (next / 65536) % 1024;

	*seed = next;
	return result;
}

static int (*native_rand)(unsigned int,unsigned int *);
static bool native_rand_failed;
static TLS bool rand_shadow;
link_public_api(void) lg_so_rand_callback(int (*)(unsigned int,unsigned int *));
void lg_so_rand_callback(int(*f)(unsigned int,unsigned int *)){native_rand=f;}
link_public_api(int) lg_so_rand_failed(int);
int lg_so_rand_failed(int clear){int value=native_rand_failed;if(clear)native_rand_failed=false;return value;}
link_public_api(int) lg_so_rand_c(unsigned int *);
int lg_so_rand_c(unsigned int *seed){return lg_rand_c(seed);}
int lg_rand_r(unsigned int *seed){if(!native_rand || rand_shadow)return lg_rand_c(seed);unsigned int next=*seed;int value=native_rand(*seed,&next);if(value<0){native_rand_failed=true;return 0;}*seed=next;return value;}

link_public_api(bool) lg_so_rand_shadow(bool);
bool lg_so_rand_shadow(bool on){bool before=rand_shadow;rand_shadow=on;return before;}
