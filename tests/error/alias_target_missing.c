// compile -c
// check "(5,12): Error at 'a': Declaration hat __attribute__((alias("missing"))), but 'missing' was never defined."
// check "(6,12): Error at 'b': Declaration hat __attribute__((alias("missing"))), but 'missing' was never defined."
// fail
extern int a __attribute__((alias("missing")));
static int b __attribute__((alias("missing")));
int *c = &b;
