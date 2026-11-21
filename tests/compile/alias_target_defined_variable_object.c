// compile -c
/*
An alias may target a variable defined in the same translation unit. Both
initialized and tentative definitions count, and a global alias may target a
static variable.
*/
int initialized_variable = 11;
extern int initialized_variable_alias __attribute__((alias("initialized_variable")));

int tentative_variable;
extern int tentative_variable_alias __attribute__((alias("tentative_variable")));

static int static_variable = 13;
extern int static_variable_alias __attribute__((alias("static_variable")));

extern int variable_chain_one __attribute__((alias("initialized_variable")));
extern int variable_chain_two __attribute__((alias("variable_chain_one")));
