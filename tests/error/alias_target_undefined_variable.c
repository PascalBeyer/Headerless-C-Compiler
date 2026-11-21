// fail "target must be defined in this translation unit."
/*
A variable alias may not target an 'extern' declaration.
*/
extern int real_variable;

extern int alias_variable __attribute__((alias("real_variable")));

int main(void){
    return alias_variable;
}
