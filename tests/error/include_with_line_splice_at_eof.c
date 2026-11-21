// fail "Error at 'include': Expected either ""-include or <>-include."

//
// The final backslash splices away the newline appended by the file loader, so
// the '#include' is still postponed when EOF is reached. This used to hit
// 'assert(context->error || !have_postponed_directive)' in
// file_tokenize_and_preprocess.
//
#include "/\
