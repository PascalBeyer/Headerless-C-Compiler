// compile -fshort-wchar
// os linux
// run

#include <stddef.h>

int main(void){
    if(sizeof(wchar_t) != 2) return 1;
    if(sizeof(L'A') != 2) return 2;

    wchar_t value = 0x1234;
    if(value != 0x1234) return 3;

    return 0;
}
