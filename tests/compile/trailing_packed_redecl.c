
struct __attribute__ ((packed)) s {
    char c;
    short s;
    int i;
    long l;
};

struct s{
    char c;
    short s;
    int i;
    long l;
} __attribute__ ((packed));


int _start(){}
