// compile -c
/*
An alias may target a function defined in the same translation unit. The
target may be global or static, and aliases may form a chain.
*/
int global_function(void){
    return 7;
}

int global_function_alias(void) __attribute__((alias("global_function")));

static int static_function(void){
    return 9;
}

int static_function_alias(void) __attribute__((alias("static_function")));

int chain_one(void) __attribute__((alias("global_function")));
int chain_two(void) __attribute__((alias("chain_one")));
