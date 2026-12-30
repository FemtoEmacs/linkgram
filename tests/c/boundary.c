/* boundary.c -- C as SBCL and Windows call it (make check-c-boundary).
 *
 * 1. SBCL leaves the floating-point traps on when it calls C, so C may raise
 *    "invalid operation" only when it is one. A caller passes a float in the
 *    first quarter of a register, and the other three hold whatever was left
 *    there. cost_stringify() must not convert those: compiled by clang without
 *    -ftrapping-math it did, and stopped linkgram on an Intel Mac.
 * 2. Windows' lg_mbrtowc() must refuse malformed UTF-8, as mbrtowc() does.
 */
#include <stdio.h>
#include <string.h>
#include "utilities.h"
#if defined(__SSE__)
#include <xmmintrin.h>
#endif

const char *cost_stringify(float cost);
static int failed = 0;

static void check(int ok, const char *what)
{
	if (!ok) { printf("FAIL C boundary: %s\n", what); failed = 1; }
}

int main(void)
{
#if defined(__SSE__) && defined(__x86_64__)
	static const float costs[] = { 0.0f, 0.5f, 2.05f, -0.5f };
	static const char * const texts[] = { "0.000", "0.500", "2.050", "-0.500" };
	const char *(*print)(__m128) = (const char *(*)(__m128))cost_stringify;
	for (int i = 0; i < 4; i++)
	{
		_MM_SET_EXCEPTION_STATE(0);
		const char *s = print(_mm_set_ps(3e20f, -4e30f, 1e20f, costs[i]));
		unsigned int raised = _MM_GET_EXCEPTION_STATE();
		check(0 == strcmp(s, texts[i]), "a cost is printed wrong");
		check(0 == (raised & _MM_EXCEPT_INVALID),
		      "printing a valid cost raises 'invalid operation'");
	}
#endif
#ifdef _WIN32
	static const char * const bad[] = { "\xC3", "\x80", "\xF0\x9F", "\xC3(", "\xED\xA0\x80", "\xE2\x82" };
	mbstate_t state;
	wchar_t guard[3] = { 7, 7, 7 };
	memset(&state, 0, sizeof(state));
	for (int i = 0; i < 6; i++)
		check((int)mbrtowc(guard, bad[i], 8, &state) < 0, "malformed UTF-8 is accepted");
	check(1 == mbrtowc(guard, "a", 8, &state) && 'a' == guard[0], "a letter");
	check(2 == mbrtowc(guard, "\xC3\xA9", 8, &state) && 0xE9 == guard[0], "an accented letter");
	check(3 == mbrtowc(guard, "\xE2\x82\xAC", 8, &state) && 0x20AC == guard[0], "a euro sign");
	check(4 == mbrtowc(guard, "\xF0\x9F\x98\x80", 8, &state), "a character beyond U+FFFF");
	check(7 == guard[1], "more than one wchar_t is written");
	check(0 == mbrtowc(guard, "", 8, &state) && 0 == guard[0], "the end of a string");
#endif
	if (!failed) printf("PASS C boundary: floating-point traps, UTF-8\n");
	return failed;
}
