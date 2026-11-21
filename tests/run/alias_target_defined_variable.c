// run
/*
Variable aliases work in the executable backend, including aliases to
initialized, tentative, and static variables.
*/
int initialized_variable = 11;
extern int initialized_variable_alias __attribute__((alias("initialized_variable")));

int tentative_variable;
extern int tentative_variable_alias __attribute__((alias("tentative_variable")));

static int static_variable = 13;
extern int static_variable_alias __attribute__((alias("static_variable")));

int main(void){
    if(initialized_variable_alias != 11) return 1;
    if(tentative_variable_alias != 0) return 2;
    if(static_variable_alias != 13) return 3;
    return 0;
}
