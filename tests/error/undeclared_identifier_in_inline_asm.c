// check "(7,14): Error at 'moose': Undeclared identifier."
// check "(11,33): Error at 'moose': Undeclared identifier."
// check "(15,23): Error at 'moose': Undeclared identifier."
// fail

__declspec(inline_asm) void inline_asm_function(){
    mov eax, moose
}

int function(){
    __asm__("mov eax, %0" : "r"(moose));
}

int _start(){
    __asm__{ mov eax, moose }
}
