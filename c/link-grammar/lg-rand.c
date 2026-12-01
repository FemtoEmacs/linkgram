/* lg-rand.c -- rand_r(), the same on every system (linkgram).
 *
 * When a sentence has more linkages than the linkage limit, Link Grammar
 * examines a random sample of them (extract-links.c), seeded the same way
 * each time, with the C library's rand_r().  But rand_r() is not the same
 * function on every system: glibc's and macOS's give different numbers, so
 * a sentence could be accepted on Linux and rejected on macOS.  The Makefile
 * compiles Link Grammar with -Drand_r=lg_rand_r, and this is glibc's
 * algorithm (stdlib/rand_r.c), so every system samples as glibc does. */

int lg_rand_r(unsigned int *seed)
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
