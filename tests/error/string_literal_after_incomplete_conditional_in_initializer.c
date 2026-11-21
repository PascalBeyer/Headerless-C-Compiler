// fail "Expected ':' in conditional expression."

//
// The malformed conditional expression leaves the initializer in error
// recovery. The following string literal used to be treated as a
// brace-enclosed string literal for the array, but its resolved type is the
// element type ('int'), not an array type. That cast was then dereferenced as
// an array type and crashed the compiler (found by the libFuzzer target).
//
int a[2] = {1?2, "x"};
