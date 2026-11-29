
#define M(a) 1

#define A M(A
        
int func_a(){
            return A);
        }

#define M2(a) a

#define B M2(A2
        
        int A2;
        
        #define A2 B
        
        int funct_b(){
            return A2);
}

void _start(){
    func_a();
    funct_b();
}
