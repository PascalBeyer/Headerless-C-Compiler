// run
/*
Function aliases work in the executable backend, including aliases to static
functions and aliases of aliases.
*/
int global_function(void){
    return 42;
}

int global_function_alias(void) __attribute__((alias("global_function")));

static int static_function(void){
    return 8;
}

int static_function_alias(void) __attribute__((alias("static_function")));

int chain_one(void) __attribute__((alias("global_function")));
int chain_two(void) __attribute__((alias("chain_one")));

int main(void){
    if(global_function_alias() != 42) return 1;
    if(static_function_alias() != 8) return 2;
    if(chain_two() != 42) return 3;
    return 0;
}
