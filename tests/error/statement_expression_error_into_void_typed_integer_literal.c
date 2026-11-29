// fail "(16,9): Syntax error at '}': Unexpected token in expression."

int function(){
    return 1; // This makes the next statement "dead".
    
    // This used to:
    //   1) Push conditional to the ast-stack.
    //   2) Find '}', report and error.
    //   3) End the statement expression and reset error.
    //   4) Handle the conditional expression it found.
    //   5) Assert, because the statement expression pushed a void typed integer literal.
    //   
    // Fixed in two ways:
    //   1) Reset the ast-stack position on error (in this case).
    //   2) Push "invalid" instead of an integer literal.
    ({7?}); 
}
