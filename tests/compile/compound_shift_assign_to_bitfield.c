
struct bitfield{ 
    short i : 4;
};

int _start(){
    (struct bitfield){0}.i >>= 5;
}
