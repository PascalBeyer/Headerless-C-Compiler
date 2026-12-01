// reject "Warning"

#define M hello

// @note Use it to cause caching.
void M(){}

#define M hello

#define M2(a) hello##a

void M2(1)(){}

#define M2(a) hello##a

int _start(){return 1;}
