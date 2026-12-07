
#include "c_dfa.c"

// @cleanup: make errors take asts, so we can print whole token ranges
enum token_type{
    TOKEN_invalid = 0,
    TOKEN_error = 1,
    TOKEN_hash = 2,
    TOKEN_hashhash = 3,
    TOKEN_newline = 4,
    TOKEN_whitespace = 5,
    TOKEN_integer_literal = 6,
    TOKEN_float_literal = 7,
    TOKEN_character_literal = 8,
    TOKEN_string_literal = 9,
    TOKEN_identifier = 10,
    TOKEN_open_paren = 11,
    TOKEN_closed_paren = 12,
    TOKEN_open_index = 13,
    TOKEN_closed_index = 14,
    TOKEN_open_curly = 15,
    TOKEN_closed_curly = 16,
    TOKEN_semicolon = 17,
    TOKEN_colon = 18,
    TOKEN_dot = 19,
    TOKEN_bitwise_not = 20,
    TOKEN_logical_not = 21,
    TOKEN_plus = 22,
    TOKEN_minus = 23,
    TOKEN_and = 24,
    TOKEN_or = 25,
    TOKEN_xor = 26,
    TOKEN_times = 27,
    TOKEN_slash = 28,
    TOKEN_mod = 29,
    TOKEN_increment = 30,
    TOKEN_decrement = 31,
    TOKEN_arrow = 32,
    TOKEN_right_shift = 33,
    TOKEN_left_shift = 34,
    TOKEN_logical_equals = 35,
    TOKEN_logical_unequals = 36,
    TOKEN_bigger_equals = 37,
    TOKEN_smaller_equals = 38,
    TOKEN_bigger = 39,
    TOKEN_smaller = 40,
    TOKEN_equals = 41,
    TOKEN_and_equals = 42,
    TOKEN_or_equals = 43,
    TOKEN_xor_equals = 44,
    TOKEN_plus_equals = 45,
    TOKEN_minus_equals = 46,
    TOKEN_left_shift_equals = 47,
    TOKEN_right_shift_equals = 48,
    TOKEN_times_equals = 49,
    TOKEN_div_equals = 50,
    TOKEN_mod_equals = 51,
    TOKEN_logical_and = 52,
    TOKEN_logical_or = 53,
    TOKEN_question_mark = 54,
    TOKEN_comma = 55,
    TOKEN_dotdot = 56,
    TOKEN_dotdotdot = 57,
    
    TOKEN_identifier_dont_expand_because_it_comes_from_a_fully_expanded_macro,
    
    // keywords
    TOKEN_enum,
    TOKEN_first_keyword = TOKEN_enum,
    
    TOKEN_struct,
    TOKEN_union, 
    
    TOKEN_typedef,
    TOKEN_static,
    TOKEN_extern,
    TOKEN_register,
    
    TOKEN_auto,
    // TOKEN_constexpr,
    
    TOKEN_atomic,
    TOKEN_unaligned,
    TOKEN_restrict,
    TOKEN_const,
    TOKEN_volatile,
    TOKEN_noreturn,
    TOKEN_alignas,
    
    TOKEN_inline,
    TOKEN_forceinline,
    
    TOKEN_sizeof,
    TOKEN_alignof,
    TOKEN_typeof,
    
    TOKEN_while,
    TOKEN_if,
    TOKEN_else,
    TOKEN_for,
    TOKEN_do,
    TOKEN_break,
    TOKEN_continue,
    TOKEN_case,
    TOKEN_default,
    TOKEN_switch,
    TOKEN_goto,
    TOKEN_return,
    
    // basic types
    TOKEN_void,
    TOKEN_first_basic_type = TOKEN_void,
    TOKEN_char,
    TOKEN_unsigned,
    TOKEN_signed,
    TOKEN_Bool,
    TOKEN_short,
    TOKEN_int, 
    TOKEN_long,
    TOKEN_int8,
    TOKEN_int16,
    TOKEN_int32,
    TOKEN_int64,
    TOKEN_int128,
    TOKEN_uint128,
    TOKEN_float,
    TOKEN_double,
    TOKEN_float128,
    
    TOKEN_last_basic_type = TOKEN_float128,
    
    TOKEN___label__,
    TOKEN___func__,
    TOKEN_static_assert,
    TOKEN_declspec,
    
    // @note: These are only ignored not really implemented.
    TOKEN_sptr,
    TOKEN_uptr,
    TOKEN_ptr32,
    TOKEN_ptr64,
    
    TOKEN_stdcall,
    TOKEN_cdecl,
    
    TOKEN_asm,
    TOKEN_embed, // Synthetic token coming from #embed.
    TOKEN_pragma_pack, // Synthetic token coming from '#pragma pack(<...>)' or '__pragma(pack(<...>))'.
    
    TOKEN_generic, // C11 _Generic
    TOKEN_thread_local, // C11 _Thread_local
    
    TOKEN_seh_try,
    TOKEN_seh_except,
    TOKEN_seh_finally,
    
    TOKEN_count,
    TOKEN_one_past_last_keyword = TOKEN_count,
};

#define AMOUNT_OF_BASIC_TYPES (TOKEN_one_past_last_basic_type - TOKEN_first_basic_type)

struct escaped_string{
    struct string string;
    
    enum string_kind{
        // @warning: we use that the string_kind is just the element size.
        // :string_kind_is_element_size
        STRING_KIND_invalid,
        STRING_KIND_utf8  = 1,  //  u8"", ""
        STRING_KIND_utf16 = 2, //  u16"", L"", u""
        STRING_KIND_utf32 = 4, //  u32"", U""
    } string_kind;
};

static struct{
    struct string keyword;
    enum token_type token_kind;
} keyword_table_entries[] = {
    // keywords
    {const_string("typedef"),       TOKEN_typedef},
    {const_string("enum"),          TOKEN_enum},
    {const_string("struct"),        TOKEN_struct},
    {const_string("union"),         TOKEN_union},
    {const_string("sizeof"),        TOKEN_sizeof},
    {const_string("_Alignof"),      TOKEN_alignof},
    {const_string("__alignof"),     TOKEN_alignof},
    {const_string("__builtin_alignof"),     TOKEN_alignof}, // Apperantly, this is supported by MSVC.
    
    {const_string("typeof"), TOKEN_typeof},
    {const_string("__typeof"), TOKEN_typeof},
    {const_string("__typeof__"), TOKEN_typeof},
    
    {const_string("return"),        TOKEN_return},
    {const_string("__unaligned"),   TOKEN_unaligned},
    {const_string("__restrict"),    TOKEN_restrict},
    {const_string("__restrict__"),  TOKEN_restrict},
    {const_string("restrict"),      TOKEN_restrict},
    {const_string("const"),         TOKEN_const},
    {const_string("__const__"),     TOKEN_const},
    {const_string("volatile"),      TOKEN_volatile},
    {const_string("__volatile__"),  TOKEN_volatile},
    {const_string("static"),        TOKEN_static}, 
    {const_string("extern"),        TOKEN_extern},
    {const_string("register"),      TOKEN_register},
    {const_string("auto"),          TOKEN_auto},
    {const_string("__auto_type"),   TOKEN_auto},
    {const_string("inline"),        TOKEN_inline},
    {const_string("_inline"),       TOKEN_inline},
    {const_string("__inline"),      TOKEN_inline},
    {const_string("__inline__"),    TOKEN_inline},
    {const_string("__forceinline"), TOKEN_forceinline}, 
    {const_string("_Noreturn"),     TOKEN_noreturn},
    {const_string("_Alignas"),      TOKEN_alignas},
    {const_string("_Atomic"),       TOKEN_atomic},
    {const_string("while"),         TOKEN_while},
    {const_string("if"),            TOKEN_if},
    {const_string("else"),          TOKEN_else},
    {const_string("for"),           TOKEN_for},
    {const_string("do"),            TOKEN_do},
    {const_string("break"),         TOKEN_break},
    {const_string("continue"),      TOKEN_continue},
    {const_string("case"),          TOKEN_case},
    {const_string("default"),       TOKEN_default},
    {const_string("switch"),        TOKEN_switch},
    {const_string("goto"),          TOKEN_goto},
    {const_string("__declspec"),    TOKEN_declspec},
    {const_string("__attribute__"), TOKEN_declspec},
    {const_string("__attribute"),   TOKEN_declspec},
    {const_string("__sptr"),        TOKEN_sptr},
    {const_string("__uptr"),        TOKEN_uptr},
    {const_string("__ptr32"),       TOKEN_ptr32},
    {const_string("__ptr64"),       TOKEN_ptr64},
    {const_string("__stdcall"),     TOKEN_stdcall},
    {const_string("__cdecl"),       TOKEN_cdecl},
    {const_string("_cdecl"),        TOKEN_cdecl},
    
    {const_string("asm"),           TOKEN_asm},
    {const_string("__asm"),         TOKEN_asm},
    {const_string("__asm__"),       TOKEN_asm},
    {const_string("__label__"),     TOKEN___label__},
    
    // basic types
    {const_string("void"),     TOKEN_void},
    {const_string("char"),     TOKEN_char},
    {const_string("unsigned"),  TOKEN_unsigned},
    {const_string("signed"),    TOKEN_signed},
    {const_string("__signed__"), TOKEN_signed},
    {const_string("_Bool"),    TOKEN_Bool},
    {const_string("short"),    TOKEN_short},
    {const_string("int"),      TOKEN_int},
    {const_string("long"),     TOKEN_long},
    {const_string("__int8"),   TOKEN_int8},
    {const_string("__int16"),  TOKEN_int16},
    {const_string("__int32"),  TOKEN_int32},
    {const_string("__int64"),  TOKEN_int64},
    {const_string("__int128_t"),   TOKEN_int128},
    {const_string("__uint128_t"),   TOKEN_uint128},
    {const_string("__int128"),     TOKEN_int128},
    {const_string("__uint128"),    TOKEN_uint128},
    {const_string("float"),    TOKEN_float},
    {const_string("double"),   TOKEN_double},
    {const_string("__float128"),   TOKEN_float128},
    {const_string("_Float128"),   TOKEN_float128},
    
    
    {const_string("__func__"),     TOKEN___func__}, // c99
    {const_string("__FUNCTION__"), TOKEN___func__}, // msvc/gcc extension
    {const_string("__FUNCSIG__"),  TOKEN___func__}, // wrong msvc-extension implementation.
    {const_string("__PRETTY_FUNCTION__"),     TOKEN___func__}, // wrong (?) gcc-extension implementation.
    
    {const_string("_Static_assert"), TOKEN_static_assert},
    {const_string("static_assert"), TOKEN_static_assert},
    
    {const_string("_Generic"), TOKEN_generic},
    {const_string("_Thread_local"), TOKEN_thread_local},
    {const_string("__thread"),      TOKEN_thread_local},
    
    {const_string("__try"), TOKEN_seh_try},
    {const_string("__except"), TOKEN_seh_except},
    {const_string("__finally"), TOKEN_seh_finally},
    
};

enum preprocessor_directive{
    DIRECTIVE_invalid,
    
    DIRECTIVE_define,
    DIRECTIVE_undef,
    DIRECTIVE_include,
    DIRECTIVE_include_next,
    DIRECTIVE_embed,
    DIRECTIVE_error,
    DIRECTIVE_warning,
    DIRECTIVE_pragma,
    DIRECTIVE_line,
    
    DIRECTIVE_if,
    DIRECTIVE_elif,
    DIRECTIVE_ifdef,
    DIRECTIVE_ifndef,
    DIRECTIVE_else,
    DIRECTIVE_endif,
    
    FIRST_DIRECTIVE_WHICH_SHOULD_BE_STILL_BE_RUN_IN_DISABLED_STATIC_IF = DIRECTIVE_if,
};

static struct{
    struct string directive;
    enum preprocessor_directive kind;
} directive_table_entries[] = {
    { const_string("if"), DIRECTIVE_if },
    { const_string("elif"), DIRECTIVE_elif },
    { const_string("ifdef"), DIRECTIVE_ifdef },
    { const_string("ifndef"), DIRECTIVE_ifndef },
    { const_string("else"), DIRECTIVE_else },
    { const_string("endif"), DIRECTIVE_endif },
    
    { const_string("define"), DIRECTIVE_define },
    { const_string("undef"), DIRECTIVE_undef },
    { const_string("include"), DIRECTIVE_include },
    { const_string("include_next"), DIRECTIVE_include_next },
    { const_string("embed"), DIRECTIVE_embed },
    { const_string("error"), DIRECTIVE_error },
    { const_string("warning"), DIRECTIVE_warning },
    { const_string("pragma"), DIRECTIVE_pragma },
    { const_string("line"), DIRECTIVE_line },
};

struct atom{
    u32 string_hash;
    u32 size;
    u8 *data;
};

struct atom atom_for_string(struct string string){
    return (struct atom){
        .data = string.data, 
        .size = (u32)string.size, 
        .string_hash = (u32)atom_hash(string),
    };
}

struct token{
    enum token_type type;
    s32 location_index;
    
    union{
        struct atom;
        struct atom atom;
    };
};

static struct string token_get_string(struct token *token){
    return (struct string){.data = token->atom.data, .size = token->atom.size};
}

static struct string atom_get_string(struct atom atom){
    return (struct string){.data = atom.data, .size = atom.size};
}

static b32 atoms_match(struct atom a, struct atom b){
    
    if(a.string_hash != b.string_hash) return false;
    if(a.size != b.size) return false;
    
    return (memcmp(a.data, b.data, a.size) == 0);
}

struct token_array{
    struct token *data;
    union{
        smm amount;
        smm size;
        smm count;
    };
};

struct raw_token{
    enum token_type type;
    u32 size;
};

struct raw_token_array{
    struct raw_token *data;
    union{
        smm amount;
        smm size;
        smm count;
    };
};

enum ast_kind{
    AST_invalid,
    AST_none = AST_invalid,
    
    // @note: these match the IR_* versions.
    AST_declaration,
    AST_function,
    AST_typedef,
    
    // Types
    AST_void_type,
    AST_integer_type,
    AST_atomic_integer_type,
    AST_float_type,
    AST_vector_type,
    AST_bitfield_type,
    AST_pointer_type,
    AST_function_type,
    AST_array_type,
    AST_struct,
    AST_union,
    AST_enum,
    
    AST_unresolved_type,
    
    
    // Unary Expressions
    AST_cast,
    AST_cast_lhs,
    
    AST_unary_postinc,
    AST_unary_postdec,
    
    AST_unary_preinc,
    AST_unary_predec,
    
    AST_unary_logical_not,
    AST_unary_bitwise_not,
    AST_unary_deref,
    AST_unary_array_index,
    AST_unary_function_call,
    AST_unary_minus,
    AST_unary_plus,
    AST_unary_address,
    
    AST_sizeof,
    AST_alignof,
    
    // Binary Expressions
    AST_binary_times,
    AST_binary_divide,
    AST_binary_mod,
    
    AST_binary_plus,
    AST_binary_minus,
    
    AST_binary_left_shift,
    AST_binary_right_shift,
    
    AST_binary_and,
    AST_binary_or,
    AST_binary_xor,
    
    // compare AST_* same order as the tokens
    AST_binary_logical_equals,
    AST_binary_logical_unequals,
    
    // We use the order of these nodes.
    AST_binary_bigger_equals,
    AST_binary_smaller_equals,
    AST_binary_bigger,
    AST_binary_smaller,
    
    AST_logical_and,
    AST_logical_and_delete,
    AST_logical_or,
    AST_logical_or_delete,
    
    // Assignment AST_*, same order as TOKEN_*_equals
    AST_assignment,
    AST_and_assignment,
    AST_or_assignment,
    AST_xor_assignment,
    AST_plus_assignment,
    AST_minus_assignment,
    AST_left_shift_assignment,
    AST_right_shift_assignment,
    AST_times_assignment,
    AST_divide_assignment,
    AST_modulo_assignment,
    
    AST_member,
    AST_member_deref,
    
    AST_comma_expression,
    
    AST_conditional_expression,
    AST_conditional_expression_true,  // 1 ? <expr> : <expr>
    AST_conditional_expression_false, // 0 ? <expr> : <expr>
    
    AST_function_call,
    
    // AST_initializer, // Used inside initializer lists.
    AST_array_range, // GNU extension: array[1 ... 5] - only allowed in initializers.
    
    // Statements
    AST_scope,
    
    AST_count,
};

#include "ir.h"

struct expr{
    struct ir *ir;
    struct token *token;
    
    struct ast_type *resolved_type;
    enum ast_kind *defined_type; 
    
    // :defined_types
    // if the ast has a 'IR_typedef' or 'AST_enum' type, we store it here for error reporting. 
    // Also if it is just promoted, we retain that information, so we can warn on 'u8 = u8 + u8' usw.
    // :retain_type_information_through_promotion 
};

enum type_flags{
    TYPE_FLAG_none          = 0x0,
    
    // @cleanup: These are also used by the dwarf backend...
    TYPE_FLAG_pdb_temporary = 0x1, 
    TYPE_FLAG_pdb_permanent = 0x2, 
    
    TYPE_FLAG_ends_in_array_of_unknown_size = 0x4,
    TYPE_FLAG_is_atomic      = 0x10,
    TYPE_FLAG_is_user_aligned = 0x20,
    TYPE_FLAG_contains_unaligned_type = 0x40,
    TYPE_FLAG_is_transparent_union = 0x80,
    TYPE_FLAG_is_signed = 0x100,
    TYPE_FLAG_is_extended_type = 0x200,
};

struct ast_type{
    enum ast_kind kind;
    enum type_flags flags;
    
    smm size;      // @note: these could be u32's probably
    smm alignment; // @note: these could be u32's probably
    
    union{
        struct{
            u32 pdb_type_index;
            u32 pdb_predecl_type_index;
        };
        u32 dwarf_form_offset;
    };
};

struct ast_list_node{
    struct ast_list_node *next;
    enum ast_kind *value;
};

struct ast_list{
    struct ast_list_node *first;
    struct ast_list_node *last;
    smm count;
};


func void ast_list_append(struct ast_list *list, struct memory_arena *arena, enum ast_kind *ast){
    struct ast_list_node *new = push_uninitialized_struct(arena, struct ast_list_node);
    if(list->last){
        list->last->next = new;
    }else{
        list->first = new;
    }
    
    new->value = ast;
    new->next = 0;
    list->last = new;
    
    list->count++;
}

#define for_ast_list(list) for(struct ast_list_node *it = (list).first; it; it = it->next)


#define DECLARATION_FLAGS_is_global                                0x1
#define DECLARATION_FLAGS_is_enum_member                           0x2
#define DECLARATION_FLAGS_is_big_function_argument                 0x4
#define DECLARATION_FLAGS_is_local_persist                         0x8

#define DECLARATION_FLAGS_need_dllimport_stub_function             0x20
#define DECLARATION_FLAGS_is_reachable_from_entry                  0x40
#define DECLARATION_FLAGS_is_static                                0x80

#define DECLARATION_FLAGS_has_no_storage_class_specifier           0x100
#define DECLARATION_FLAGS_is_dllimport                             0x200
#define DECLARATION_FLAGS_is_dllexport                             0x400
#define DECLARATION_FLAGS_is_selectany                             0x800

#define DECLARATION_FLAGS_is_extern                                0x1000
#define DECLARATION_FLAGS_is_unnamed                               0x2000 // Used for struct and array literals, to not emit a symbol for them.
#define DECLARATION_FLAGS_is_thread_local                          0x4000
#define DECLARATION_FLAGS_is_intrinsic                             0x8000
#define DECLARATION_FLAGS_is_used                                  0x10000
#define DECLARATION_FLAGS_is_unused                                0x20000
#define DECLARATION_FLAGS_is_alias                                 0x40000
#define DECLARATION_FLAGS_is_weak                                  0x80000


struct ast_declaration{
    // @WARNING: This needs to match the part in ast_function.
    union{
        struct ir base;
        enum ir_kind kind;
    };
    
    struct ast_type *type;
    enum ast_kind *defined_type; // Either 'AST_enum' or 'AST_typedef' or 'null' :defined_types
    struct token *identifier;
    struct string asm_name; // For: void fake_name() __asm__("real_name")
    struct string alias_target; // For: '__attribute__((alias("real_name")))'
    
    smm offset_on_stack; // - stack relative if the declarations  is in a function scope
    
    // :dllimport_loading
    // memory_location and relative_virtual_address for dllimports, describe the entry in the dllimport table.
    
    u8 *memory_location; // if it is global a pointer to the evaluated initializer.
    smm relative_virtual_address; // In object files this is the offset in section.
    smm symbol_table_index;
    struct compilation_unit *compilation_unit;
    
    // @note: The 'assign_expr' is either a 'AST_compound_literal' or an 'AST_identifier'.
    //        Both of these start with an 'ast_identifier'.
    //        This is sort of confusing, as the 'initializer' has to be "interpreted",
    //        and starts of with the "lhs".
    //        For enum members this is an AST_integer_literal.
    struct ir *assign_expr; // the rhs of '=' if it exists, @WARNING: same slot as function->scope
    
    s64 overwrite_alignment;
    
    b64 flags;
    
    // Used to report 'declaration is not used' and 'declaration is only ever written' for local declarations.
    u32 _times_referenced;
    u32 _times_written;
    
    struct {
        struct declaration_reference_node *first;
        struct declaration_reference_node *last;
    } referenced_declarations;
    
    struct import_node *import_node;
};

#define debug_match(decl, name) if(atoms_match((decl)->identifier->atom, atom_for_string(string(#name)))) os_debug_break();

struct declaration_list{
    struct ast_type *type_specifier;
    enum ast_kind *defined_type_specifier;
    
    struct ast_scope *is_function_definition;
    struct ast_declaration *had_declaration;
};

struct ast_pointer_type{
    struct ast_type base;
    struct ast_type *pointer_to;
    enum ast_kind *pointer_to_defined_type; // :defined_types
};

struct ast_unresolved_type{
    struct ast_type base;
    enum ast_kind kind; // AST_union, AST_struct or AST_enum
    struct token *sleeping_on;
    struct ast_scope *containing_scope;
};

static struct string type_prefix_for_unresolved_type(struct ast_unresolved_type *unresolved){
    if(unresolved->kind == AST_union)  return string("union");
    if(unresolved->kind == AST_struct) return string("struct");
    if(unresolved->kind == AST_enum)   return string("enum");
    
    invalid_code_path;
}

struct ast_array_type{
    struct ast_type base;
    b32 is_of_unknown_size; // @cleanup: why does this exits, should this not be a flag?
    smm amount_of_elements;
    struct ast_type *element_type;
    enum ast_kind *element_type_defined_type; // :defined_types
};

struct ast_bitfield_type{
    struct ast_type base;
    struct ast_type *base_type;
    u32 bit_index;
    u32 width;
};

struct ast_vector_type{
    struct ast_type base;
    struct ast_type *base_type;
};

static smm get_declaration_alignment(struct ast_declaration *decl){
    smm alignment = decl->type->alignment;
    if(decl->overwrite_alignment) alignment = decl->overwrite_alignment;
    return alignment;
}

static smm get_declaration_size(struct ast_declaration *decl){
    smm size = decl->type->size;
    if(decl->assign_expr && decl->assign_expr->kind == IR_compound_literal){
        struct ir_compound_literal *compound_literal = (struct ir_compound_literal *)decl->assign_expr;
        size += compound_literal->trailing_array_size;
    }
    return size;
}

static struct string get_declaration_symbol(struct ast_declaration *decl){
    return decl->asm_name.data ? decl->asm_name : atom_get_string(decl->identifier->atom);
}

enum scope_flags{
    SCOPE_FLAG_none              = 0x0,
    SCOPE_FLAG_can_continue      = 0x1,
    SCOPE_FLAG_can_break         = 0x2,
    SCOPE_FLAG_is_function_scope = 0x4, // This is the root scope of a functions, this might still have a parent, if the function is local.
    
    SCOPE_FLAG_found_an_alive_break = 0x10, // This is set if there is a 'break' statement in a block which does not return.
    SCOPE_FLAG_found_an_alive_continue = 0x20, // This is set if there is a 'continue' statement in a block which does not return.
};

struct ast_scope{
    struct ast_scope *parent;
    
    struct{
        struct ast_scope *next;
        struct ast_scope *first;
        struct ast_scope *last; // @note: if the order does not matter, we could eliminate this member... not sure.
        smm count;
    } subscopes;
    
    struct token *token;
    
    struct ir_asm_block *asm_block;
    
    struct cleanup_call{
        struct cleanup_call *next;
        struct ast_function *function;
        struct ast_declaration *declaration;
    } *cleanup_calls;
    
    enum scope_flags flags;
    
    // @note: A hash table for the declarations.
    struct ast_declaration **declarations;
    u32 amount_of_declarations;
    u32 current_max_amount_of_declarations;
    
    struct ast_compound_type **compound_types;
    u32 amount_of_compound_types;
    u32 current_max_amount_of_compound_types;
    
    // These are offsets into the ir until code generation, then they are offsets into the function.
    u32 start_offset;
    u32 end_offset;
};

static struct token *get_initializer_token(struct ast_declaration *decl){
    if(decl->flags & DECLARATION_FLAGS_is_enum_member) return decl->identifier;
    
    if(decl->kind == IR_function){
        struct ast_scope *scope = (struct ast_scope *)decl->assign_expr;
        return scope->token;
    }
    
    assert(decl->assign_expr && (decl->assign_expr->kind == IR_identifier || decl->assign_expr->kind == IR_compound_literal));
    struct ir_identifier *ident = (struct ir_identifier *)decl->assign_expr;
    return ident->decl->identifier;
}

struct compound_member{
    struct token *name;
    struct ast_type *type;
    enum ast_kind *defined_type;
    
    // :next_member_increment
    // 
    // Sigh, because of :member_list_contains_both_linear_and_nested and designated initializer that might initialize union members we have to keep track of the next member that is to be initialized.
    smm next_member_increment; 
    union{
        smm offset_in_type;
        smm enum_value;
    };
};

struct ast_compound_type{
    struct ast_type base;
    struct token *identifier;
    struct compilation_unit *compilation_unit;
    
    // For enums, the implementation-defined compatible integer type.
    struct ast_type *enum_underlying_type;
    
    // A dynamic array for the members.
    // Contains both the linear members (meaning unnamed members "expanded") 
    // as well as the nested members. :member_list_contains_both_linear_and_nested
    struct compound_member *members;
    u32 amount_of_members;
    u32 current_max_amount_of_members;
};


struct ast_function_type{
    struct ast_type base;
    struct ast_type *return_type;
    enum ast_kind *return_type_defined_type;
    
    enum ast_function_type_flags{
        FUNCTION_TYPE_FLAGS_is_varargs = 0x1,
        FUNCTION_TYPE_FLAGS_is_printlike = 0x2,
        FUNCTION_TYPE_FLAGS_is_noreturn = 0x4,
        
        // @cleanup: These seem like they should not be on the type.
        FUNCTION_TYPE_FLAGS_is_inline_asm = 0x8,
        FUNCTION_TYPE_FLAGS_is_seh_intrinsic = 0x10,
        FUNCTION_TYPE_FLAGS_is_seh_filter = 0x20,
        FUNCTION_TYPE_FLAGS_is_constructor = 0x40,
        FUNCTION_TYPE_FLAGS_needs_custom_argument_parsing = 0x80,
    } flags;
    
    enum calling_convention{
        CALLING_CONVENTION_windows_x64,
        CALLING_CONVENTION_system_V,
    } calling_convention;
    
    struct ast_list argument_list;
};

struct seh_exception_handler{
    struct seh_exception_handler *next;
    u32 start_offset_in_function;
    u32 end_offset_in_function;
    struct ast_function *filter_function;
};

struct ast_function{
    union{
        struct{
            union{
                struct ir base;
                enum ir_kind kind;
            };
            struct ast_function_type *type;
            struct ast *defined_type; // either 'AST_enum' or 'IR_typedef' or 'null'
            struct token *identifier;
            struct string asm_name; // For: void fake_name() __asm__("real_name")
            struct string alias_target; // For: '__attribute__((alias("real_name")))'
            smm offset_in_text_section;
            u8 *memory_location; // @cleanup: rename? this is where the thing onces emitted. here for patching
            smm relative_virtual_address; // needs to be 64 bit, as we point to it not knowing its size
            smm symbol_table_index; // for .obj
            struct compilation_unit *compilation_unit;
            struct ast_scope *scope; // @WARNING: We use that this is in the same slot as 'ast_declaration->assign_expr'.
            smm overwrite_alignment;
            u64 decl_flags;
            
            u32 times_referenced;
            u32 times_written;
            
            struct {
                struct declaration_reference_node *first;
                struct declaration_reference_node *last;
            } referenced_declarations;
            
            struct import_node *import_node;
        };
        struct ast_declaration as_decl;
    };
    
    u8 *start_in_ir_arena;
    u8 *end_in_ir_arena;
    
    
    smm byte_size;
    
    smm rsp_subtract_offset;
    
    // After parsing this is what we need for declarations, and then in emit 
    // it gets adjusted to the full thing (including stack spilling usw).
    smm stack_space_needed; 

    smm amount_of_jump_labels;
    
    struct ast_list static_variables;    
    
    // debug info:
    
    struct{ // @cleanup: should we have a line information arena?
        struct function_line_information{
            u32 flags; // Currently only 'is_statement'.
            u32 column;
            u32 line;
            u32 offset;// :function_line_information - This is first the offset in the 'ir_arena', then later the offset in the code.
        } *data;
        smm size;
        smm capacity;
    } line_information;
    
    smm debug_size;
    u8 *debug_info;
    u32 debug_symbol_offset;
    u32 pushed_register_mask; // (1 << REGISTER_XXX) is set if we pushed that register in the prolog
    
    struct seh_exception_handler *seh_exception_handler;
};

struct ast_label{
    struct ast_label *next;
    
    struct token *token;
    struct atom ident;
    
    int referenced : 1;
    int unused : 1;
    int statement_expression_index;
    smm local_label_number; // for context->local_label_list
    
    struct ir_jump_node *jump_label;
};

struct ast_goto{
    struct ast_goto *next;
    
    struct token *token;
    struct atom ident;
    
    int statement_expression_index;
    
    struct ir_jump_node *jump;
};

struct conditional_expression_information{
    struct ir *cast;
    struct ir_identifier *temp;
    struct ir_jump_node *end_jump;
};

///////////////////////////////////////////////////////////////////////////////////////////////////////

