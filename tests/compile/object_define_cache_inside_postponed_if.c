
// Regression test for object-like define caching during a postponed directive.
//
// '#if A' postpones the directive and collects its tokens with
// 'have_postponed_directive' set. On that path the cache is never initialized
// (and later the directive tokens are rewound), so storing an entry there used
// to compute the size from an uninitialized 'cached_expanded_tokens.data'.
// The next ordinary use of A then tried to copy that many tokens and reported
// "Ran out of memory!".
//
// Reduced from ui/display-surface.c in the QEMU build.

#define A 1

#if A
#endif

int x = A;

int main(){
    return x == 1 ? 0 : 1;
}
