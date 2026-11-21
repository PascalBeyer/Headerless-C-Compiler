// fail "target must be defined in this translation unit."
/*
A function alias may not target a function that is only declared, even if the
alias itself is referenced.
*/
extern int real_function(void);

int alias_function(void) __attribute__((alias("real_function")));

int main(void){
    return alias_function();
}
