
#define F(x) (x)
#define A F

#define B F(

int _start(){
    A(1);
    A(2);
    B 3);
    B 4);
    
#define C __LINE__
    _Static_assert(C == 14);
    _Static_assert(C == 15);
    _Static_assert(C == 16);
    
#define D __COUNTER__
    _Static_assert(D == 0);
    _Static_assert(D == 1);
    _Static_assert(D == 2);
    
    return 0;
}
