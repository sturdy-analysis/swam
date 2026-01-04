//
// Created by flo on 12/2/25.
//

/*
* C Nesting Examples
* Demonstrates where each C language construct can legally appear.
* This file compiles (except where noted in comments) and shows the legal
* nesting relationships of structs, unions, enums, typedefs, functions,
* variables, and block scopes.
*/

/* ============================= */
/* 1. FILE-SCOPE DECLARATIONS */
/* ============================= */

#include <stddef.h>

typedef int T_File; /* typedef at file scope */


struct S_File { /* struct definition at file scope */
    int a;
    struct Inner_File { /* nested struct inside struct */
        int b;
    } inner1;
    struct Inner_File1 {
        int b;
    };
    struct Inner_File inner2;
};


enum E_File { E1, E2 }; /* enum definition */

void example_scope(void) {
    T_File file;
    struct S_File file1;
    enum E_File file2;
}

void f_file_decl(int x); /* function declaration at file scope */


/* Function prototype inside file scope */
void f_prototype(double d);


/* ============================= */
/* 2. FUNCTION DEFINITION */
/* ============================= */


void f_file_decl(int x) { /* function definition */
    x = x + 1;
    if (x > 5) {
        int y = 5;
        x = x * y;
    } else {
        x = x + 5;
    }
    return;
}

/* ============================= */
/* 3. BLOCK-SCOPE DECLARATIONS */
/* ============================= */


void block_scope_demo(void) {
    int local_var = 10; /* local variable */
    typedef char T_Local; /* typedef allowed in block scope */
    long double floatingvar = 0.1; //dwarf 5 uses DW_ATE_float as the encoding

    struct S_Local { /* struct defined in block scope */
        T_Local c; /* typedef used inside local struct */
    } s;

    enum E_Local { A, B }; /* enum at block scope */
    enum E_Local local;
    void f_local_decl(int); /* function *declaration* in block scope */

    /* Nested block */
    {
        enum E_Local { A, B, C }; /* enum at block scope */
        int nested_var = 20;
        struct S_Nested { int z; } sn; /* struct inside nested block */
        enum E_Local local_var;
    }
}


/* ============================= */
/* 4. MUTUALLY RECURSIVE FUNCTIONS */
/* ============================= */
void g2(void); /* forward declaration */
void g1(void) { g2(); }
void g2(void) { g1(); }

/* ============================= */
/* 5. STRUCTS USING OTHER STRUCTS */
/* ============================= */

struct A;
struct B { struct A *a; }; /* allowed: pointer to incomplete type */

/*enable/disable forward declaration*/
/*
struct A {
   int a;
    int b;
};
*/
struct B instB;


struct Flex { /*flexible array member*/
    size_t len;
    char data[];   /* standard C99+ */
};

//struct Flex* flex = malloc(sizeof(struct Flex) + 5 * sizeof(char));

/* ============================= */
/* 6. 'EXOTIC' TYPES AND KEYWORDS */
/* ============================= */


_Bool bool1;
_Complex long double cplx; //20 Byte large base type!

const char* char_ptr;

/*variable length arrays*/
void vla_example(int n) {
    int fla[10];
    int vla[n];   /* UB if n <= 0 */
    vla[0] = 0;
}
// not considered so far: atomics, wchar_t, volatile