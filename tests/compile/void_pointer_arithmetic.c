// compile -Wall
// check "(12,22): Warning 26 at '+': Pointer arithmetic on void-pointers is a GNU extension."
// check "(13,22): Warning 26 at '+=': Pointer arithmetic on void-pointers is a GNU extension."
// check "(15,27): Warning 26 at '+': Pointer arithmetic on function-pointers is a GNU extension."
// check "(16,27): Warning 26 at '+=': Pointer arithmetic on function-pointers is a GNU extension."

void *asd = 0;
void (*func_ptr)(void) = 0;

void _start(){
    
    void *asd2 = asd + 3;
    void *asd3 = asd += 3;
    
    void *asd4 = func_ptr + 1;
    void *asd5 = func_ptr += 1;
}

