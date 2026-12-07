
#include "std.c"

#ifdef _WIN32
#include "windows.c"
#else
#include "linux.c"
#endif

#include "options.h"

#include "timing.c"
#include "ast.c"
#include "cli.c"
#include "instruction_table.h"

struct parse_work{
    struct token_array tokens;
    struct token *sleeping_ident; // the one who sleeps. can be null if we don't know yet. For error reporting
    struct compilation_unit *compilation_unit;
    
    u64 pragma_alignment;
    
    struct ast_function *function; // This is here to communicate between 'worker_parse_global_scope_entry' and 'worker_parse_function'.
};

struct work_tokenize_file{
    struct string absolute_file_path;
    smm file_size;
    struct compilation_unit *compilation_unit;
};

struct work_queue_entry{
    struct work_queue_entry *next;
    struct token *sleeping_on;
    void *data;
};

struct work_queue{
    union{
        struct{
            struct work_queue_entry *end;
            struct work_queue_entry *begin;
        };
        m128 mem;
    };
    
    // incremented when pushed on, decremented if work is finished
    smm work_entries_in_flight;
};

//_____________________________________________________________________________________________________________________

struct thread_info{
    struct context *context;
    s64 thread_index;
};

struct sleeper_node{
    union{
        struct{
            struct token *token;
            u64 first_sleeper_and_sleep_purpose; // work_queue_entry * | sleep_purpose
        };
        m128 mem;
    };
};

enum sleep_purpose{
    SLEEP_on_decl,
    SLEEP_on_array_size,
    SLEEP_on_struct,
    
    SLEEP_PURPOSE_mask = 0x3,
};

struct sleeper_table{
    struct sleeper_node *nodes;
    u64 amount_of_nodes;
    u64 capacity;
    u64 mask;
    
    s64 is_locked_for_growing;
    s64 threads_in_flight;
};


//_____________________________________________________________________________________________________________________
// Ast table

struct ast_node{
    union{
        struct{
            struct token *token;
            enum ast_kind *ast;
        };
        m128 mem;
    };
};

struct ast_table{
    struct ast_node *nodes;
    u64 amount_of_nodes;
    u64 capacity;
    u64 mask;
    
    s64 is_locked_for_growing;
    s64 threads_in_flight;
};


func struct ast_table ast_table_create(smm initial_capacity){
    struct ast_table ret = zero_struct;
    ret.capacity = initial_capacity;
    ret.mask = ret.capacity - 1;
    smm byte_size = ret.capacity * sizeof(struct ast_node);
    ret.nodes = os_allocate_memory(byte_size);
    
    if(!ret.nodes){
        print("Memory failure in ast table creation\n"); 
        os_panic(1);
    }
    
    return ret;
}

func void maybe_grow_ast_table__internal(struct ast_table *table){
    
    if(table->amount_of_nodes + 1 > (table->capacity >> 1)){
        
        // Lets wait until there are not threads in flight.
        while(atomic_load(s64, table->threads_in_flight));
        
        u64 old_capacity = table->capacity;
        struct ast_node *old_nodes = table->nodes;
        table->capacity <<= 1;
        void *memory = os_allocate_memory(table->capacity * sizeof(*table->nodes));
        if(!memory){
            print("Memory failure in ast table.\n");
            os_panic(1);
        }
        table->nodes = memory;
        table->mask = table->capacity - 1;
        
        for(u64 i = 0; i < old_capacity; i++){
            struct ast_node *node = old_nodes + i;
            if(!node->token) continue;
            
            u64 slot = node->token->atom.string_hash & table->mask;
            for(u64 slot_offset = 0; slot_offset < table->capacity; slot_offset++){
                struct ast_node *new_node = table->nodes + ((slot + slot_offset) & table->mask);
                if(new_node->token) continue;
                *new_node = *node;
                break;
            }
        }
        os_free_memory_all(old_nodes, old_capacity * sizeof(*old_nodes));
        
        // print_ast_table(table);
    }
    
}

func enum ast_kind *ast_table_add_or_return_previous_entry(struct ast_table *table, enum ast_kind *ast_to_insert, struct token *token){
    while(true){
        if(atomic_load(s64, table->is_locked_for_growing)) continue;
        
        // @cleanup: maybe these conditions need atomic loads
        if(table->amount_of_nodes + 1 > (table->capacity >> 1)){
            
            // ***
            
            //spin until WE set table->is_locked_for_growing
            void *old_is_locked = atomic_compare_and_swap(&table->is_locked_for_growing, (void *)true, (void *)false);
            if(old_is_locked) continue;
            // we are the thread that set 'is_locked_for_growing' to true
            
            // we could have set the condition ironiously if the actuall growing thead finished while
            // we were at ***, so lets check the condition again
            
            maybe_grow_ast_table__internal(table);
            // unlock
            table->is_locked_for_growing = false;
        }
        
        break;
    }
    
    atomic_preincrement(&table->threads_in_flight);
    
    // @WARNING: this portion needs to stay in sync with :c_compat_build_global_definition_table
    
    assert(ast_to_insert);
    u64 index = (token->atom.string_hash & table->mask);
    assert(index < table->capacity);
    
    struct ast_node to_insert;
    to_insert.token = token;
    to_insert.ast = ast_to_insert;
    
    for(u64 i = 0; i < table->capacity; i++){
        struct ast_node *node = table->nodes + index;
        enum ast_kind *ast = node->ast;
        
        if(ast){
            if(node->token == token || atoms_match(node->token->atom, token->atom)){
                atomic_predecrement(&table->threads_in_flight);
                return ast;
            }
            index += 1;
            index &= table->mask;
        }else{
            b32 success = atomic_compare_and_swap_128(&node->mem, to_insert.mem, &(m128)zero_struct);
            if(success){
                atomic_add((s64 *)&table->amount_of_nodes, 1);
                atomic_predecrement(&table->threads_in_flight);
                return null;
            }
            // @note: Don't increment, as someone could have just added _us_ in here and we then
            //        want to return the redecl.
        }
    }
    
    invalid_code_path;
}

func enum ast_kind *ast_table_get(struct ast_table *table, struct atom atom){
    while(atomic_load(s64, table->is_locked_for_growing));
    
    atomic_preincrement(&table->threads_in_flight);
    
    u64 index = atom.string_hash & table->mask;
    assert(index < table->capacity);
    
    for(u64 i = 0; i < table->capacity; i++){
        struct ast_node *node = table->nodes + index;
        enum ast_kind *ast = node->ast;
        
        if(!ast) {
            atomic_predecrement(&table->threads_in_flight);
            return null;
        }
        if(atoms_match(node->token->atom, atom)){
            atomic_predecrement(&table->threads_in_flight);
            return ast;
        }
        
        index += 1;
        index &= table->mask;
    }
    
    invalid_code_path;
}


//_____________________________________________________________________________________________________________________

struct file{
    struct os_file os_file; // Used for hashing
    struct string contents;
    char *absolute_file_path;
    
    s32 file_index;
    int is_system_include;
    
    int in_progress;
    
    u8 **line_table;
    smm lines;
    smm amount_of_times_included; // not counting pragma(once)
    
    struct raw_token_array tokens;
    
    
    union{
        struct{
            // pdb debug info
            u32 offset_in_names;
            u32 offset_in_f4;
        };
        struct{
            // elf debug info
            u32 file_number;
        };
    };
};

struct import_node{
    struct import_node *next;
    
    enum import_node_kind{
        IMPORT_NODE_so,
        IMPORT_NODE_dll,
    } kind; // not sure if we actually need this.
    
    u16 ordinal_hint;
    u8 import_by_ordinal;
    
    struct string import_name;
    u8 *memory_location;
    
    // If the declaration has the DECLARATION_FLAGS_need_dllimport_stub_function flag set, we have to emit a stub as well.
    u32 stub_relative_virtual_address;
    u8 *stub_memory_location;
};

struct import_library_node{
    struct import_library_node *next;
    struct string name;
    
    struct{
        struct import_node *first;
        struct import_node *last;
        smm count;
    } import_list;
};

struct library_node{
    struct library_node *next;
    
    struct string path;
    struct os_file file;
    
    enum library_node_kind{
        LIBRARY_NODE_archive,
        LIBRARY_NODE_shared_object,
    } kind;
    
    struct ar_library_node{
        u32  amount_of_members;
        u32 *member_offsets;
        u32  amount_of_symbols;
        u16 *symbol_member_indices;
        
        struct string *import_symbol_string_table;
    } archive;
    
    struct so_library_node{
        u32 *hash_buckets;
        u32 *hash_chains;
        u32 hash_bucket_count;
        
        
        u64 dynamic_symbol_count;
        u64 dynamic_symbol_section_offset;
        u64 dynamic_symbol_table_entry_size;
        
        u8 *string_table;
        u64 string_table_size;
    } shared_object;
};


// for #pragma comment(linker, "/ALTERNATENAME:strdup=_strdup")
struct alternate_name{
    struct alternate_name *next;
    struct token *token;
    struct atom source;
    struct atom destination;
};

struct keyword_table_entry{
    struct atom keyword;
    enum token_type type;
};

struct directive_table_entry{
    struct atom directive;
    enum preprocessor_directive type;
};

enum compile_stage{
    COMPILE_STAGE_none,
    
    COMPILE_STAGE_tokenize_files,
    COMPILE_STAGE_parse_global_scope_entries,
    COMPILE_STAGE_parse_function,
    COMPILE_STAGE_emit_code,
    //COMPILE_STAGE_patch,
    
    COMPILE_STAGE_count,
};

enum output_file_type{
    OUTPUT_FILE_unset,
    OUTPUT_FILE_exe,
    OUTPUT_FILE_dll,
    OUTPUT_FILE_obj,
    OUTPUT_FILE_efi,
    OUTPUT_FILE_elf,
};

// :globals
static struct{
    
    // :options (don't change after initialization!)
    struct cli_options cli_options;
    
    // @note: These are used for the PDB, so they have Windows slashes on windows.
    struct string working_directory;
    struct string compiler_path;
    
    struct thread_info *thread_infos;
    smm thread_count;
    b32 threads_should_exit;
    
    // These 3 members are highly dependent on each other.
    enum subsystem subsystem;
    enum output_file_type output_file_type;
    struct atom entry_point_name;
    
    int compile_to_object;
    
    struct ast_function *entry_point;
    
    struct string_list system_include_directories;     // full paths
    
    union{
        struct compilation_unit{
            struct compilation_unit *next;
            
            smm index;
            struct ast_table static_declaration_table;
            
            struct sleeper_table static_sleeper_table;
            
            struct file *main_file;
            
            struct{
                struct is_token_static{
                    struct token *token;
                    b32 is_static;
                } *data;
                smm size;
                smm capacity;
            } is_token_static_table;
            
            struct token_array tokens;
            
            struct macro_expansion_record{
                s32 file_index;
                s32 macro_expansion_index;
                
                u8 *expanded_token;
                u8 *defined_token;
            } *macro_expansion_records;
            u64 amount_of_macro_expansion_records;
            
            struct include_record{
                struct file *file;
                s32 parent_include_index;
                u8 *include_token;
            } *include_records;
            u64 amount_of_include_records;
            u64 include_records_capacity;
            
        } hacky_global_compilation_unit;
        
        struct{
            struct compilation_unit *first_compilation_unit;
            smm hacky_global_compilation_unit_index;
            struct ast_table global_declarations;
            struct sleeper_table declaration_sleeper_table;
        };
    };
    
    struct ast_table external_declarations_at_function_scope; // This is only used when compiling to an object file, where it is valid to have an unresolved exernal symbol at function scope.
    struct ast_table compound_types;
    struct sleeper_table compound_sleeper_table;
    
    struct{
        struct compilation_unit *first;
        struct compilation_unit *last;
    } compilation_units;
    
    struct raw_token_array predefined_tokens;
    
    struct{
        struct import_library_node *first;
        struct import_library_node *last;
        smm amount;
    } import_libraries;
    
    struct string_list library_paths;
    struct{
        struct specified_library{
            struct specified_library *next;
            struct string library_path;
            struct token *pragma_compilation_unit_token;
        } *first, *last;
    } specified_libraries;
    struct{
        struct library_node *first;
        struct library_node *last;
        smm amount;
    } libraries;
    
    struct {
        struct alternate_name *first;
        struct alternate_name *last;
    } alternate_names; // maybe weak aliases?
    
    struct string_list pragma_compilation_units;
    
    // A perfect hash table to lookup keywords.
    smm keyword_table_size;
    struct keyword_table_entry *keyword_table;
    
    // A perfect hash table to lookup preprocessor directives.
    smm directive_table_size;
    struct directive_table_entry *directive_table;
    
    HANDLE preprocessed_file_handle;
    int    skip_line_directives;
    
    struct memonic_info{
        struct string string;
        enum memonic memonic;
    } memonic_table[0x1000];
    
    // Global run time structures (have to be thead aware).
    
    struct{
        struct file *invalid_file; // 'file_index = -1' is the invalid file, used for predefined tokens.
        struct file *data[0x10000];
        smm size;
    } file_table;
    
    struct {
        struct system_include_file_entry{
            struct string include_string;  // the/file.h (for including <the/file.h> or "the/file.h".
            char *absolute_file_path;      // C:/path/to/include/the/file.h
            smm file_size;
            union{
                struct file *file;  // 0, then 1, then the pointer to the file.
                smm in_progress;
            };
        } *entries;
        
        smm capacity;
        smm count;
    } system_include_table;
    
    b32 an_error_has_occurred;
    
    // @cleanup: Maybe put cacheline sized pad around these global structures?
    enum compile_stage compile_stage;
    struct work_queue work_queue_tokenize_files;
    struct work_queue work_queue_parse_global_scope_entries;
    struct work_queue work_queue_parse_functions;
    struct work_queue work_queue_emit_code;
    HANDLE wake_event;
    
    // constant global stuff
    struct file invalid_file;
    struct atom keyword_cdecl;
    struct atom keyword_stdcall;
    
    // extended attributes:
    struct atom one_before_first_extended_attribute;
    
    // Common attributes
    struct atom keyword_thread;
    struct atom keyword_align;
    struct atom keyword_aligned;
    struct atom keyword_noreturn;
    struct atom keyword_Noreturn;
    struct atom keyword_noinline;
    
    // MSVC declspecs
    struct atom keyword_dllimport;
    struct atom keyword_dllexport;
    struct atom keyword_selectany;
    struct atom keyword_used;
    struct atom keyword_unused;
    struct atom keyword_alias;
    
    // GNU declspecs
    struct atom keyword_transparent_union;
    struct atom keyword_constructor;
    struct atom keyword_cleanup;
    struct atom keyword_fallthrough;
    struct atom keyword_vector_size;
    
    // hlc declspecs
    struct atom keyword_inline_asm;
    struct atom keyword_packed;
    struct atom keyword_printlike;
    
    struct atom one_past_last_extended_attribute;
    
    struct atom pragma_once;
    struct atom pragma_pack;
    struct atom pragma_comment;
    struct atom pragma_compilation_unit; // hlc extension
    
    struct atom keyword__VA_ARGS__;
    
    struct atom invalid_identifier;
    
    // :hlc_extensions
    struct atom keyword_data;
    struct atom keyword_size;
    struct atom keyword_main;
    
    // We build a graph of all global declaration-references:
    // for executables  this will be all dllexports and the entry point.
    // for object files this will be all declaration with external storage class.
    struct declaration_reference_node{
        struct declaration_reference_node *next;
        struct ast_declaration *declaration;
        struct token *token;
    } *globally_referenced_declarations;
    
    
    // 
    // Basic types:
    // @WARNING: The non-atomic version need to stay in the same order as the atomic versions, 
    //           so that we can use address manipulation to go from atomic to non atomic.
    //           (See :translate_atomic_to_non_atomic_and_back)
    // 
    
    struct ast_type typedef_void;
    struct ast_type typedef_Bool;
    
    struct ast_type typedef_s8;
    struct ast_type typedef_u8;
    
    struct ast_type typedef_s16;
    struct ast_type typedef_u16;
    
    struct ast_type typedef_s32;
    struct ast_type typedef_u32;
    
    struct ast_type typedef_s64;
    struct ast_type typedef_u64;
    
    struct ast_type typedef_s128;
    struct ast_type typedef_u128;
    
    struct ast_type typedef_f32;
    struct ast_type typedef_f64;
    struct ast_type typedef_f80;
    struct ast_type typedef_f128;
    
    struct ast_type padding[1]; // @note: This padding is here so we can calculate the unsigned types using 'type_index/2 + == f64'.
    struct ast_type typedef_atomic_bool;
    
    struct ast_type typedef_atomic_s8;
    struct ast_type typedef_atomic_u8;
    
    struct ast_type typedef_atomic_s16;
    struct ast_type typedef_atomic_u16;
    
    struct ast_type typedef_atomic_s32;
    struct ast_type typedef_atomic_u32;
    
    struct ast_type typedef_atomic_s64;
    struct ast_type typedef_atomic_u64;
    
    struct ast_type typedef_atomic_s128;
    struct ast_type typedef_atomic_u128;
    
    struct ast_type typedef_poison;
    struct ast_type typedef_auto;
    
    struct ast_pointer_type typedef_void_pointer;
    struct ast_pointer_type typedef_Bool_pointer;
    struct ast_pointer_type typedef_s8_pointer;
    struct ast_pointer_type typedef_u8_pointer;
    struct ast_pointer_type typedef_s16_pointer;
    struct ast_pointer_type typedef_u16_pointer;
    struct ast_pointer_type typedef_s32_pointer;
    struct ast_pointer_type typedef_u32_pointer;
    struct ast_pointer_type typedef_s64_pointer;
    struct ast_pointer_type typedef_u64_pointer;
    struct ast_pointer_type typedef_s128_pointer;
    struct ast_pointer_type typedef_u128_pointer;
    struct ast_pointer_type typedef_f32_pointer;
    struct ast_pointer_type typedef_f64_pointer;
    struct ast_pointer_type typedef_f80_pointer;
    struct ast_pointer_type typedef_f128_pointer;
    
    struct ast_vector_type typedef_m128;
    struct ast_vector_type typedef_m256;
    
    struct ast_function_type *seh_filter_funtion_type;
    
    //
    // Invalid/Default values
    //
    struct ast_declaration zero_decl;
    struct ir empty_statement;
    struct ir guard_ast;
    struct token *invalid_identifier_token;
    struct token invalid_token;
    struct raw_token invalid_raw_token;
    struct ast_declaration *poison_declaration;
    
    struct ast_declaration *tls_index_declaration;
    
    struct token *seh_used;
    struct ast_function *C_specific_handler_declaration;
    
    enum calling_convention default_calling_convention;
} globals;

//_____________________________________________________________________________________________________________________

// @note: should be in 'ast.c' but globals has to be defined...

// this is fine, as typedef's and enum's actually resolved to these.
func b32 type_is_signed(struct ast_type *type){
    return (type->flags & TYPE_FLAG_is_signed) != 0;
}

func b32 type_is_arithmetic(struct ast_type *type){
    return (type->kind == AST_integer_type || type->kind == AST_atomic_integer_type || type->kind == AST_float_type);
}

func b32 type_is_array_of_unknown_size(struct ast_type *type){
    if(type->kind == AST_array_type){
        struct ast_array_type *array = (struct ast_array_type *)type;
        if(array->is_of_unknown_size) return true;
    }
    return false;
}

//_____________________________________________________________________________________________________________________

enum register_kind{
    REGISTER_KIND_gpr,
    REGISTER_KIND_xmm,
    REGISTER_KIND_count,
};

func enum register_kind get_register_kind_for_type(struct ast_type *type){
    enum register_kind kind = REGISTER_KIND_gpr;
    
    if(type == &globals.typedef_f32 || type == &globals.typedef_f64){
        kind = REGISTER_KIND_xmm;
    }
    
    if(type->kind == AST_vector_type){
        kind = REGISTER_KIND_xmm;
    }
    
    return kind;
}

struct register_allocator{
    struct emit_location *emit_location_map[16];
    u32 rolling_index;
};

//_____________________________________________________________________________________________________________________
// jump nodes

struct jump_node{
    struct jump_node *next;
    u8 *patch_location;
    smm jump_from;
};

enum jump_context_condition{
    JUMP_CONTEXT_jump_always,
    JUMP_CONTEXT_jump_on_true,
    JUMP_CONTEXT_jump_on_false,
};

struct jump_context{
    struct{
        struct jump_node *first;
        struct jump_node *last;
    } jump_list;
};

//_____________________________________________________________________________________________________________________

struct pragma_once_list_node{
    struct pragma_once_list_node *next;
    struct file *file;
};


// @note: thread local datum
struct context{
    //
    // General
    //
    struct memory_arena scratch; // Cleared after every thread_do_work.
    struct memory_arena *arena; // Right now never cleared. Think later about how we can minimize memory usage.
    struct memory_arena ir_arena;
    struct memory_arena emit_arena; // Used for declarations and code.
    
    struct thread_info *thread_info;
    
    struct{
        struct define_slot{
            u32 hash;
            u32 node_index_plus_1; // 0 marks an empty slot
        } *slots;
        struct define_node **nodes;
        u64 nodes_amount;
        u64 nodes_capacity;
        u64 mask;
        u64 amount;
        u64 capacity;
    } define_table;
    
    struct{
        struct pragma_once_list_node *first;
        struct pragma_once_list_node *last;
    } pragma_once_file_list;
    
    struct{
        struct token_stack_node{
            // WARNING: We explicitly initialize all of the members of this struct in some places instead of zero initializing it. Initialize with `push_to_token_stack`.
            struct token_array tokens;
            smm at;
            
            struct define_node *define_to_reenable_on_exit;
        } *nodes;
        
        smm size;
        smm blocked_size; // For argument expansion, we want to use the same stack, but "block" the previous tokens from being accessed.
        smm capacity;
    } token_stack;
    
    struct{
        struct include_stack_node{
            // WARNING: We explicitly initialize all of the members of this struct in some places instead of zero initializing it. Initialize with `push_to_include_stack`.
            struct raw_token_array tokens;
            struct file *file;
            smm include_record_index;
            
            smm at;
            smm offset;
        } *nodes;
        
        smm size;
        smm capacity;
    } include_stack;
    
    struct static_if_evaluate_stack_node *static_if_evaluate_stack;
    smm static_if_stack_at;
    smm static_if_stack_capacity;
    
    b32 static_if_evaluate_should_skip_undefined_identifier; // used to not report errors for example for '#if defined(_MSC_VER) && _MSC_VER > 1337'
    b32 in_static_if_condition; // used to not process defined as a macro outside of a #if condition.
    
    u32 rescan_macro_expansion_index;
    s32 define_generation;
    
    u64 counter_define_value;
    
    //
    // parsing
    //
    
    // these members are now only for the parser
    struct token_array tokens;
    smm token_at; // :token_at_overshoot this does not have to be in bounds of the token array
    
#define MAX_STACK_USAGE kilo_bytes(512)
    u8 *low_stack_address;
    b32 in_lhs_expression;
    s32 ast_serializer;
    
    struct{
        struct pragma_pack_node *first;
        struct pragma_pack_node *last;
    } pragma_pack_stack;
    smm pragma_alignment;
    
    // Dead code elimination:
    // 
    // We want to eliminate dead code.
    // This is necessary both for thing like sizeof, alignof and typeof 
    // and also such that disabled blocks do not require the functions to be referenced.
    // 
    // What we are currently doing:
    //     1. Track if we are returning a value.
    //     2. Track if we are currently in a dead expression.
    // 
    // The difficulties are:
    //     1. no-return functions
    //     2. statement expressions
    //     3. labels
    //     
    // In accordance with gcc, we do not allow jumps into statement expressions using goto:
    // 
    //    statement_expression_and_labels.c:9:39: error: jump into statement expression
    //        9 |     if(strcmp(argv[1], "moose") == 0) goto alive;
    //          |                                       ^~~~
    //    statement_expression_and_labels.c:11:19: note: label 'alive' defined here
    //       11 |     return 0 && ({alive: 1; goto alive; });
    //          |                   ^~~~~
    //          
    // Hence, if an expression is dead, it cannot be resurrected.
    // Therefore, code is dead, if
    // 
    //     1. We are not in a dead expression (prevent_evaluation_for_dead_code).
    //     2. A previous statement did not already return a value.
    //     
    // For expressions, we always know where they start and end, hence we can simply use
    // ranges that we build on the stack.
    // 
    // For statements, it isn't as easy, as any sub-statement could contain a scope
    // that contains a label, reviving (parts of) the statement.
    // 
    // The value `current_statement_returns_a_value` is only set iff we are confident
    // that the code is not reachable. Like, immediately after a return etc.
    // 
    // In these cases, we can skip emitting code for expression statements.
    // 
    smm prevent_evaluation_for_dead_code;
    int current_statement_returns_a_value;
    
    struct ast_scope *statement_expression_scope;
    struct expr statement_expression_return;
    
    // Keep track of a unique statement_expression_index such that we can 
    // easily error on goto between statement expressions.
    int statement_expression_index;
    int statement_expression_index_allocator;
    
    smm in_exception_filter;
    smm in_finally_block;
    smm filter_function_index;
    
    struct ast_stack_entry{
        enum ast_kind ast_kind;
        struct token *token;
        
        struct expr operand;
        void *other;
    } ast_stack[1024];
    smm ast_stack_at;
    
    struct ast_scope *current_scope;
    struct ast_function *current_function;       // This is set by `worker_parse_function` and later by `worker_emit_code`.
    struct ast_declaration *current_declaration; // This is set by `worker_parse_global_scope_entry`.
    struct compilation_unit *current_compilation_unit;
    
    struct ir_switch *current_switch;
    struct expr current_switch_on;
    struct token *current_switch_default_label_token;
    int current_switch_was_alive;
    int current_switch_on_constant_found_case;
    
    struct token *in_inline_asm_function;
    b32 current_asm_flags;
    
    smm jump_label_index;
    smm current_break_label;
    smm current_continue_label;
    // smm if_true_label;  // Used to track that && and || jump to the correct place if inside 
    // smm if_false_label;
    
    smm function_file_index;
    smm last_line_pushed; // :function_line_information
    smm last_offset_pushed;
    
    struct {
        struct ast_goto *first;
        struct ast_goto *last;
    } goto_list;
    struct {
        struct ast_label *first;
        struct ast_label *last;
    } label_list;
    
    struct {
        struct ast_label *first;
        struct ast_label *last;
    } local_label_list;
    
    //
    // Error stream
    //
    struct {
        struct error_report_node *first;
        struct error_report_node *last;
    } error_list;
    
    // This is set if we encounter a non-fatal error. We exit the current statement
    // then skip tokens until we see a token we expect, and hope that from there we
    // are able to still provide decent error messages.
    b32 should_exit_statement; 
    
    // An error occurred, it need not be fatal, if it is fatal (no other errors in the 
    // global scope entry should be reported) should_sleep is also set.
    b32 error; 
    
    // Avoid reporting too many errors/warnings.
    u32 warnings_reported;
    u32 errors_reported;
    
    //
    // Fields for 'begin_error_report' and 'end_error_report'.
    //
    b32 in_error_report;
    u32 errors_in_this_report; // Used to decide if we should set 'context->error' when the report ends.
    struct error_report_node *current_error_node;
    
    //
    // Sleeping
    //
    b32 should_sleep; // set in '_parser_sleep', we should exit the global scope entry.
    struct token *sleep_on;
    enum sleep_purpose sleep_purpose;
    s64 sleep_line;
    struct token *sleeping_ident;
    struct token *maybe_in_cast; // :sizeof/alignof threading bug
    
    //
    // Emiting
    //
    u8 *current_emit_base;
    smm current_emit_offset_of_rsp; // done in register_declaration
    struct token *inline_asm_mode;
    struct ast_function *current_inline_asm_function;
    struct emit_location *asm_block_return;
    
    smm function_argument_stack_space_needed;
    smm temporary_stack_allocator;
    smm temporary_stack_high_water_mark;
    
    smm va_reg_save_area_offset;
    smm va_overflow_arg_area_offset;
    
    u32 va_float_register_start;
    u32 va_integer_register_start;
    
    union{
        struct{
            struct register_allocator gpr_allocator;
            struct register_allocator xmm_allocator;
        };
        struct register_allocator register_allocators[REGISTER_KIND_count];
    };
    
    struct emit_location *register_sp;
    struct emit_location *register_bp;
    
    struct jump_context *break_jump_context;
    struct jump_context *continue_jump_context;
    struct jump_context *jump_to_function_epilog;
    b32 should_not_emit_ret_jump;
    enum calling_convention current_function_calling_convention;
    
    struct jump_label_information{
        struct jump_context context;
        smm jump_location;
    } *jump_labels;
    
    struct {
        struct inline_asm_function_argument *first;
        struct inline_asm_function_argument *last;
    } inline_asm_function_arguments;
    
    struct{
        struct ir_emitted_float_literal *first;
        struct ir_emitted_float_literal *last;
        smm amount_of_float_literals;
    } emitted_float_literals;
    
    struct{
        struct ir_string_literal *first;
        struct ir_string_literal *last;
        smm amount_of_strings;
    } string_literals;
    
    struct ast_list global_struct_and_array_literals; // Used for struct and array literals at global (or local persist) scope.
    
    struct ast_list local_functions;
    struct ast_list local_dllimports;
    
    struct{
        struct alloca_patch_node *first;
        struct alloca_patch_node *last;
    } alloca_patch_nodes;
    
    //
    // Patching
    //
    struct {
        struct patch_node *first;
        struct patch_node *last;
    } local_patch_list;
    
    struct timing_events timing_events;
};

//_____________________________________________________________________________________________________________________
// Patching

enum patch_kind{
    PATCH_none,
    PATCH_absolute,
    PATCH_rip_relative,
    PATCH_gotpc_rel,      // RIP-relative load of a GOT entry.
    PATCH_section_offset, // Used for thread local storage.
    PATCH_tls_gottpoff,   // Used for thread local storage if -fPIC is used.
    PATCH_count,
};

struct patch_node{
    struct patch_node *next;
    
    enum patch_kind kind;
    struct ir *source;
    struct ast_declaration *dest_declaration;
    smm location_offset_in_dest_declaration;
    smm location_offset_in_source_declaration;
    smm rip_at;
};

func void emit_patch(struct context *context, enum patch_kind kind, struct ir *source_decl, smm source_offset, struct ast_declaration *dest_declaration, smm dest_offset, smm rip_at){
    
    struct patch_node *patch_node = push_uninitialized_struct(context->arena, struct patch_node); // @note: `arena` is pre-zeroed.
    patch_node->source = source_decl;
    patch_node->dest_declaration = dest_declaration;
    patch_node->location_offset_in_dest_declaration   = dest_offset;
    patch_node->location_offset_in_source_declaration = source_offset;
    patch_node->kind = kind;
    patch_node->rip_at = rip_at;
    
    if(kind == PATCH_absolute){
        assert(patch_node->location_offset_in_dest_declaration + 8 <= get_declaration_size(dest_declaration));
    }
    
    sll_push_back(context->local_patch_list, patch_node);
}

//_____________________________________________________________________________________________________________________
// Reference graph.

func void add_global_reference_for_declaration(struct memory_arena *arena, struct ast_declaration *declaration){
    // assert(globals.compile_stage == COMPILE_STAGE_parse_global_scope_entries); This is not true anymore because of __C_specific_handler.
    
    struct declaration_reference_node *node = push_struct(arena, struct declaration_reference_node);
    node->declaration = declaration;
    node->token = declaration->identifier;
    
    struct declaration_reference_node *list;
    do{
        list = atomic_load(struct declaration_reference_node *, globals.globally_referenced_declarations);
        node->next = list;
    }while(atomic_compare_and_swap(&globals.globally_referenced_declarations, node, list) != list);
}

func void add_specified_library(struct memory_arena *arena, struct string library, struct token *pragma_compilation_unit_token){
    struct specified_library *specified_library = push_struct(arena, struct specified_library);
    specified_library->library_path = library;
    specified_library->pragma_compilation_unit_token = pragma_compilation_unit_token;
    
    sll_push_back(globals.specified_libraries, specified_library);
}

//_____________________________________________________________________________________________________________________

#include "diagnostic.c"
//_____________________________________________________________________________________________________________________


func struct string push_token_string(struct context *context, struct token *token, b32 print_whitespace_and_comments){
    if(token->type == TOKEN_whitespace){
        if(print_whitespace_and_comments){
            return push_format_string(&context->scratch, "%.*s", token->size, token->data);
        }else{
            return string(" ");
        }
    }else if(token->type == TOKEN_newline){
        return string("\n");
    }else{
        return token_get_string(token);
    }
}


static enum ir_type ir_type_from_type(struct ast_type *type){
    u64 index = type - &globals.typedef_void;
    if(index <= (u64)(&globals.typedef_atomic_u64 - &globals.typedef_void)){
        return (enum ir_type)index;
    }
    
    if(type->kind == AST_pointer_type) return IR_TYPE_pointer;
    if(type->kind == AST_bitfield_type) return IR_TYPE_bitfield;
    
    if(type == &globals.typedef_poison) return IR_TYPE_void;
    
    invalid_code_path;
}

func struct string basic_type_string(struct ast_type *type){
    
    enum ir_type ir_type = ir_type_from_type(type);
    
    static struct string type_to_string[] = {
        [IR_TYPE_void] = const_string("void"),
        [IR_TYPE_bool] = const_string("_Bool"),
        
        [IR_TYPE_s8] = const_string("char"), 
        [IR_TYPE_u8] = const_string("unsigned char"), 
        
        [IR_TYPE_s16] = const_string("short"), 
        [IR_TYPE_u16] = const_string("unsigned short"), 
        
        [IR_TYPE_s32] = const_string("int"),
        [IR_TYPE_u32] = const_string("unsigned int"),
        
        [IR_TYPE_s64] = const_string("long long"), 
        [IR_TYPE_u64] = const_string("unsigned long long"),
        
        [IR_TYPE_f32] = const_string("float"),
        [IR_TYPE_f64] = const_string("double"),
        [IR_TYPE_f80] = const_string("long double"),
        [IR_TYPE_f128] = const_string("__float128"),
        
        [IR_TYPE_atomic_bool] = const_string("_Atomic(_Bool)"),
        
        [IR_TYPE_atomic_s8] = const_string("_Atomic(char)"), 
        [IR_TYPE_atomic_u8] = const_string("_Atomic(unsigned char)"), 
        
        [IR_TYPE_atomic_s16] = const_string("_Atomic(short)"), 
        [IR_TYPE_atomic_u16] = const_string("_Atomic(unsigned short)"), 
        
        [IR_TYPE_atomic_s32] = const_string("_Atomic(int)"),
        [IR_TYPE_atomic_u32] = const_string("_Atomic(unsigned int)"),
        
        [IR_TYPE_atomic_s64] = const_string("_Atomic(long long)"), 
        [IR_TYPE_atomic_u64] = const_string("_Atomic(unsigned long long)"),
    };
    
    return type_to_string[ir_type];
}

//_____________________________________________________________________________________________________________________

#include "ar.c"

//_____________________________________________________________________________________________________________________

func struct string push_type_string(struct memory_arena *arena, struct memory_arena *scratch, struct ast_type *type);

func void push_type_string__inner(struct string_list *list, struct memory_arena *arena, struct memory_arena *scratch, struct ast_type *type){
    switch(type->kind){
        case AST_void_type:
        case AST_float_type:
        case AST_integer_type:
        case AST_atomic_integer_type:{
            string_list_prefix(list, scratch, basic_type_string(type));
        }break;
        case AST_union: case AST_struct: case AST_enum:{
            struct ast_compound_type *compound = cast(struct ast_compound_type *)type;
            if(compound->identifier->type == TOKEN_identifier){
                string_list_prefix(list, scratch, token_get_string(compound->identifier));
            }else{
                string_list_prefix(list, scratch, string("<unnamed>"));
            }
            char *prefix = "enum ";
            if(compound->base.kind == AST_union)  prefix = "union ";
            if(compound->base.kind == AST_struct) prefix = "struct ";
            string_list_prefix(list, scratch, cstring_to_string(prefix));
        }break;
        case AST_pointer_type:{
            struct ast_pointer_type *pointer = cast(struct ast_pointer_type *)type;
            
            string_list_prefix(list, scratch, string("*"));
            
            push_type_string__inner(list, arena, scratch, pointer->pointer_to);
        }break;
        case AST_unresolved_type:{
            struct ast_unresolved_type *unresolved = (struct ast_unresolved_type *)type;
            string_list_prefix(list, scratch, token_get_string(unresolved->sleeping_on));
            
            struct string type_prefix = type_prefix_for_unresolved_type(unresolved);
            
            string_list_prefix(list, scratch, string(" "));
            string_list_prefix(list, scratch, type_prefix);
        }break;
        case AST_function_type:{
            struct ast_function_type *function = cast(struct ast_function_type *)type;
            
            if(list->amount_of_strings){
                string_list_prefix(list, scratch, string("("));
                string_list_postfix(list, scratch, string(")"));
            }
            
            string_list_postfix(list, scratch, string("("));
            for_ast_list(function->argument_list){
                struct ast_declaration *decl = cast(struct ast_declaration *)it->value;
                struct string decl_type = push_type_string(scratch, scratch, decl->type);
                string_list_postfix(list, scratch, decl_type);
                if(it->next) string_list_postfix(list, scratch, string(", "));
            }
            string_list_postfix(list, scratch, string(")"));
            
            push_type_string__inner(list, arena, scratch, function->return_type);
        }break;
        case AST_array_type:{
            struct ast_array_type *arr = (struct ast_array_type *)type;
            
            if(list->amount_of_strings){
                string_list_prefix(list, scratch, string("("));
                string_list_postfix(list, scratch, string(")"));
            }
            
            struct string array_postfix = push_format_string(scratch, "[%lld]", arr->amount_of_elements);
            string_list_postfix(list, scratch, array_postfix);
            
            push_type_string__inner(list, arena, scratch, arr->element_type);
            
        }break;
        case AST_bitfield_type:{
            struct ast_bitfield_type *bitfield = cast(struct ast_bitfield_type *)type;
            push_type_string__inner(list, arena, scratch, bitfield->base_type);
            struct string width = push_format_string(scratch, ": %u", bitfield->width);
            string_list_postfix(list, scratch, width);
        }break;
        case AST_vector_type:{
            struct ast_vector_type *vector_type = (struct ast_vector_type *)type;
            push_type_string__inner(list, arena, scratch, vector_type->base_type);
            struct string width = push_format_string(scratch, " __vector_size(%lld)__", vector_type->base.size);
            string_list_postfix(list, scratch, width);
        }break;
        invalid_default_case();
    }
}


// if arena == scratch this requires an additional copy
func struct string push_type_string(struct memory_arena *arena, struct memory_arena *scratch, struct ast_type *type){
    struct temporary_memory temp = begin_temporary_memory(scratch);
    
    struct string_list list = zero_struct;
    push_type_string__inner(&list, arena, scratch, type);
    struct string ret = string_list_flatten(list, arena);
    
    end_temporary_memory(temp);
    
    if(arena == scratch){
        ret = push_string_copy(arena, ret);
    }
    
    return ret;
}

//_____________________________________________________________________________________________________________________
// Work Queue

func void work_queue_append_list(struct work_queue *queue, struct work_queue_entry *list_begin, struct work_queue_entry *list_end, smm amount){
    // first update the 'work_entries_in_flight', so this is not temporary 0.(or in general less, than it should)
    atomic_add(&queue->work_entries_in_flight, amount);
    
    struct work_queue_entry *end;
    
    int queue_was_empty = 0;
    
    while(true){
        end = atomic_load(struct work_queue_entry *, queue->end);
        if(!end){ // queue is empty
            struct work_queue mem;
            mem.begin = list_begin;
            mem.end = list_end;
            b32 success = atomic_compare_and_swap_128(&queue->mem, mem.mem, &(m128)zero_struct);
            if(success){
                queue_was_empty = 1;
                goto end;
            }
            continue;
        }
        if(atomic_compare_and_swap(&queue->end, list_end, end) == end) break;
    }
    
    // @cleanup: should this write be atomic?
    end->next = list_begin;
    
    end:;
    
    if(queue_was_empty && globals.wake_event){
#if _WIN32
        SetEvent(globals.wake_event);
        ResetEvent(globals.wake_event);
#endif
    }
}

func void work_queue_add(struct work_queue *queue, struct work_queue_entry *entry){
    
    // if(queue == &globals.work_queue_stage_one) assert(globals.compile_stage == COMPILE_STAGE_tokenize_files_and_parse_global_scope_entries);
    
    entry->next = 0;
    work_queue_append_list(queue, entry, entry, 1);
}

func struct work_queue_entry *work_queue_get_work(struct work_queue *queue){
    struct work_queue read;
    while(true){
        memset(&read, 0, sizeof(read));
        b32 empty = atomic_compare_and_swap_128(&queue->mem, read.mem, &read.mem);
        if(empty) return null;
        
        // if not both pointers are null neither should be
        assert(read.begin && read.end);
        
        if(read.begin == read.end){
            struct work_queue zero = zero_struct;
            b32 success = atomic_compare_and_swap_128(&queue->mem, zero.mem, &read.mem);
            if(success) return read.begin;
            continue;
        }
        
        if(read.begin->next == null) continue; // the add write has not yet completed, stall until then
        if(atomic_compare_and_swap(&queue->begin, read.begin->next, read.begin) == read.begin) break;
    }
    
    return read.begin;
}

func void work_queue_push_work(struct context *context, struct work_queue *queue, void *data){
    if(context->should_sleep) return;
    assert(context->arena->temp_count == 0);
    struct work_queue_entry *work = push_uninitialized_struct(context->arena, struct work_queue_entry); // @note: No need to zero, 'arena' never has any non-zero bytes.
    work->data = data;
    work_queue_add(queue, work);
}

//_____________________________________________________________________________________________________________________
// 

// @note: this function exists partially to decide whether identifiers should sleep in the 
//        'compilation->static_sleeper_table' or in 'globals.sleeper_table'
func enum identifier_is_static_result{
    IDENTIFIER_is_static,
    IDENTIFIER_is_locally_defined_but_non_static,
    IDENTIFIER_is_not_defined_locally,
} compilation_unit_is_static_table_lookup_whether_this_identifier_is_static(struct compilation_unit *compilation_unit, struct atom atom){
    
    smm hash = atom.string_hash;
    for(smm i = 0; i < compilation_unit->is_token_static_table.capacity; i++){
        smm index = (hash + i) & (compilation_unit->is_token_static_table.capacity - 1);
        
        if(!compilation_unit->is_token_static_table.data[index].token){
            // @hmm: if something does not have a declaration in that scope we dont have it 
            //       so we cannot check this table for static, but to be defined somewhere 
            //       so we can see it, it hast to be extern, so 'is_static' is false.
            //                                               - 25.01.2021
            // report_warning(context, null, 
            //         "Non-fatal internal compiler error: Pre-Parse did not discover this identifier. This means that we might process this declarations whit '%s'-storage class, which might be incorrect because of another declaration.", is_static ? "static" : "non-static");
            return IDENTIFIER_is_not_defined_locally;
        }
        
        // @cleanup: warn and shit
        if(atoms_match(atom, compilation_unit->is_token_static_table.data[index].token->atom)){
            if(compilation_unit->is_token_static_table.data[index].is_static){
                return IDENTIFIER_is_static;
            }else{
                return IDENTIFIER_is_locally_defined_but_non_static;
            }
        }
    }
    invalid_code_path;
}

func struct ast_table *compilation_unit_get_declaration_table_for_ident(struct compilation_unit *compilation_unit, struct atom atom){
    
    if(compilation_unit_is_static_table_lookup_whether_this_identifier_is_static(compilation_unit, atom) == IDENTIFIER_is_static){
        // Try to look it up in the compilation unit.
        return &compilation_unit->static_declaration_table;
    }else{
        // Look it up in global scope.
        return &globals.global_declarations;
    }
}

func struct sleeper_table sleeper_table_create(smm capacity){
    struct sleeper_table sleeper_table = zero_struct;
    sleeper_table.capacity = capacity;
    sleeper_table.mask = sleeper_table.capacity - 1;
    smm byte_size = sleeper_table.capacity * sizeof(struct sleeper_node);
    sleeper_table.nodes = os_allocate_memory(byte_size);
    if(!sleeper_table.nodes){ print("Memory failure in sleeper table\n"); os_panic(1);}
    return sleeper_table;
}

func void sleeper_table_maybe_grow(struct sleeper_table *table){
    while(true){
        if(atomic_load(s64, table->is_locked_for_growing)) continue;
        
        if(table->amount_of_nodes + 1 > (table->capacity >> 1)){
            // ***
            
            // spin until WE set table->is_locked_for_growing
            void *old_is_locked = atomic_compare_and_swap(&table->is_locked_for_growing, (void *)true, (void *)false);
            if(old_is_locked) continue;
            // we are the thread that set 'is_locked_for_growing' to true
            
            // we could have set the condition ironiously if the actuall growing thead finished while
            // we were at ***, so lets check the condition again
            
            if(table->amount_of_nodes + 1 > (table->capacity >> 1)){
                
                // Lets wait until there are not threads in flight
                while(atomic_load(s64, table->threads_in_flight));
                
                u64 old_capacity = table->capacity;
                struct sleeper_node *old_nodes = table->nodes;
                table->capacity <<= 1;
                void *memory = os_allocate_memory(table->capacity * sizeof(*table->nodes));
                if(!memory){
                    print("Memory failure in ast table.\n");
                    os_panic(1);
                }
                table->nodes = memory;
                table->mask =(table->capacity - 1);
                
                for(u64 i = 0; i < old_capacity; i++){
                    struct sleeper_node *node = old_nodes + i;
                    if(!node->token) continue;
                    
                    struct token *token = node->token;
                    
                    enum sleep_purpose sleep_purpose = node->first_sleeper_and_sleep_purpose & SLEEP_PURPOSE_mask;
                    
                    u64 slot = (token->string_hash + 0x1337 * sleep_purpose) & table->mask;
                    for(u64 slot_offset = 0; slot_offset < table->capacity; slot_offset++){
                        struct sleeper_node *new_node = table->nodes + ((slot + slot_offset) & table->mask);
                        if(new_node->token) continue;
                        *new_node = *node;
                        break;
                    }
                }
                
                os_free_memory_all(old_nodes, old_capacity * sizeof(*old_nodes));
            }
            
            // unlock
            table->is_locked_for_growing = false;
        }
        break;
    }
}

func void sleeper_table_add(struct sleeper_table *table, struct work_queue_entry *entry, struct token *token, enum sleep_purpose sleep_purpose){
    sleeper_table_maybe_grow(table);
    
    atomic_preincrement(&table->threads_in_flight);
    
    assert(token);
    assert(entry);
    
    u64 index = (token->string_hash + 0x1337 * sleep_purpose) & table->mask;
    assert(index < table->capacity);
    
    struct sleeper_node to_insert;
    to_insert.token = token;
    to_insert.first_sleeper_and_sleep_purpose = (u64)entry | sleep_purpose;
    entry->next = null;
    
    for(u32 i = 0; i < table->capacity; i++){
        struct sleeper_node *node = table->nodes + index;
        if(node->token){
            
            struct token *test_token = node->token;
            
            if(atoms_match(test_token->atom, token->atom) && (node->first_sleeper_and_sleep_purpose & SLEEP_PURPOSE_mask) == sleep_purpose){
                // Add entry to the list 'node->first_sleeper_and_sleep_purpose' atomically.
                u64 entry_and_sleep_purpose = (u64)entry | sleep_purpose;
                
                u64 first_sleeper_and_sleep_purpose;
                do{
                    first_sleeper_and_sleep_purpose = atomic_load(u64, node->first_sleeper_and_sleep_purpose);
                    if(!(first_sleeper_and_sleep_purpose & ~SLEEP_PURPOSE_mask)){
                        // @note: first_sleeper == null means that the node has been "deleted".
                        // if we deleted the entry within the time it took to go to sleep, we requeue it
                        assert(globals.compile_stage == COMPILE_STAGE_parse_global_scope_entries);
                        work_queue_add(&globals.work_queue_parse_global_scope_entries, entry);
                        atomic_predecrement(&table->threads_in_flight);
                        return;
                    }
                    
                    struct work_queue_entry *list = (struct work_queue_entry*)(first_sleeper_and_sleep_purpose & ~SLEEP_PURPOSE_mask);
                    entry->next = list;
                }while(atomic_compare_and_swap_u64(&node->first_sleeper_and_sleep_purpose, entry_and_sleep_purpose, first_sleeper_and_sleep_purpose) != first_sleeper_and_sleep_purpose);
                
                atomic_predecrement(&table->threads_in_flight);
                return;
            }else{
                index += 1;
                index &= table->mask;
            }
        }else{
            b32 success = atomic_compare_and_swap_128(&node->mem, to_insert.mem, &(m128)zero_struct);
            if(success){
                atomic_add((s64 *)&table->amount_of_nodes, 1);
                atomic_predecrement(&table->threads_in_flight);
                return;
            }
        }
    }
    
    invalid_code_path;
}

func u64 sleeper_table_delete(struct sleeper_table *table, struct token *token, enum sleep_purpose sleep_purpose){
    sleeper_table_maybe_grow(table);
    atomic_preincrement(&table->threads_in_flight);
    
    assert(token);
    
    u64 index = (token->string_hash + 0x1337 * sleep_purpose) & table->mask;
    assert(index < table->capacity);
    
    struct sleeper_node to_insert;
    to_insert.token = token;
    to_insert.first_sleeper_and_sleep_purpose = sleep_purpose;
    
    for(u64 i = 0; i < table->capacity; i++){
        struct sleeper_node *node = table->nodes + index;
        if(!node->token){
            b32 success = atomic_compare_and_swap_128(&node->mem, to_insert.mem, &(m128)zero_struct);
            if(success){
                atomic_add((s64 *)&table->amount_of_nodes, 1);
                atomic_predecrement(&table->threads_in_flight);
                return 0;
            }
            else continue;
        }
        
        struct token *test_token = node->token;
        
        if(atoms_match(test_token->atom, token->atom) && (node->first_sleeper_and_sleep_purpose & SLEEP_PURPOSE_mask) == sleep_purpose){
            
            struct sleeper_node compare = to_insert;
            b32 already_done = atomic_compare_and_swap_128(&node->mem, to_insert.mem, &compare.mem);
            if(already_done) {
                atomic_predecrement(&table->threads_in_flight);
                return 0; // someone beat us to the delete
            }
            
            u64 ret = compare.first_sleeper_and_sleep_purpose;
            b32 success = atomic_compare_and_swap_128(&node->mem, to_insert.mem, &compare.mem);
            if(success){
                atomic_predecrement(&table->threads_in_flight);
                return ret;
            }
        }else{
            index += 1;
            index &= table->mask;
        }
    }
    
    invalid_code_path;
}

func void wake_up_sleepers(struct sleeper_table *sleeper_table, struct token *sleep_on, enum sleep_purpose sleep_purpose){
    
    assert(globals.compile_stage == COMPILE_STAGE_parse_global_scope_entries);
    
    u64 first_sleeper_and_sleep_purpose = sleeper_table_delete(sleeper_table, sleep_on, sleep_purpose);
    if(first_sleeper_and_sleep_purpose & ~SLEEP_PURPOSE_mask){
        struct work_queue_entry *first = (struct work_queue_entry *)(first_sleeper_and_sleep_purpose & ~SLEEP_PURPOSE_mask);
        struct work_queue_entry *last = first;
        smm amount = 1;
        for(; last->next; last = last->next) amount++;
        
        work_queue_append_list(&globals.work_queue_parse_global_scope_entries, first, last, amount);
    }
}

//_____________________________________________________________________________________________________________________

#include "preprocess.c"
//_____________________________________________________________________________________________________________________

func struct token *push_dummy_token(struct memory_arena *arena, struct atom token_atom, enum token_type token_type){
    
    struct token *token = push_struct(arena, struct token);
    token->type   = token_type;
    token->atom   = token_atom;
    token->location_index = -1; // invalid file index.
    
    return token;
}

func struct parse_work *push_parse_work(struct context *context, struct token_array tokens, struct compilation_unit *compilation_unit, struct ast_function *function){
    struct parse_work *parse_work = push_uninitialized_struct(context->arena, struct parse_work); // @note: No need to zero, 'arena' never has any non-zero bytes.
    parse_work->tokens = tokens;
    parse_work->compilation_unit = compilation_unit;
    parse_work->function = function;
    parse_work->pragma_alignment = context->pragma_alignment;
    
    return parse_work;
}

//_____________________________________________________________________________________________________________________
// lookup_* calls. These are here as they have to think about threading.

func struct ast_type *lookup_compound_type(struct context *context, struct atom ident){
    
    for(struct ast_scope *it = context->current_scope; it; it = it->parent){
        for(u32 i = 0; i < it->amount_of_compound_types; i++){
            struct ast_compound_type *type = it->compound_types[i];
            if(atoms_match(ident, type->identifier->atom)){
                return &type->base;
            }
        }
    }
    
    return (struct ast_type *)ast_table_get(&globals.compound_types, ident);
}

func struct ast_declaration *lookup_declaration(struct ast_scope *root_scope, struct compilation_unit *compilation_unit, struct atom ident){
    
    struct ast_declaration *lookup = null;
    
    for(struct ast_scope *scope = root_scope; scope; scope = scope->parent){
        
        smm hash = ident.string_hash;
        for(smm table_index = 0; table_index < scope->current_max_amount_of_declarations; table_index++){
            smm index = (table_index + hash) & (scope->current_max_amount_of_declarations - 1);
            
            struct ast_declaration *decl = scope->declarations[index];
            
            if(!scope->declarations[index]) break;
            
            if(atoms_match(ident, decl->identifier->atom)){
                lookup = decl;
                goto double_break;
            }
        }
        
        //
        // Break if this is a function scope. This will prevent local functions from accessing the local variables.
        //
        if(scope->flags & SCOPE_FLAG_is_function_scope) break;
    }
    double_break:;
    
    if(!lookup){
        struct ast_table *ast_table = compilation_unit_get_declaration_table_for_ident(compilation_unit, ident);
        lookup = cast(struct ast_declaration *)ast_table_get(ast_table, ident);
    }
    
    return lookup;
}


// :unresolved_types
static struct ast_type *lookup_unresolved_type(struct ast_type *type){
    struct ast_unresolved_type *unresolved = (struct ast_unresolved_type *)type;
    struct atom ident = unresolved->sleeping_on->atom;
    
    // 
    // If the unresolve type was declared at global scope, only look it up globally,
    // as it could have been shadowed locally. Furthermore, only look the type up in 
    // its scope, so it cannot be shadowed in a deeper scope we are currently in.
    // 
    // This makes it so
    // 
    // int main(){
    //     struct asd *asd;
    //     {
    //         struct asd {int a;};
    //         asd->a; 
    //     }
    // }
    // 
    // does not compile.
    // 
    
    struct ast_type *resolved = null;
    
    if(unresolved->containing_scope){
        
        struct ast_scope *scope = unresolved->containing_scope;
        
        for(u32 compound_index = 0; compound_index < scope->amount_of_compound_types; compound_index++){
            struct ast_compound_type *compound = scope->compound_types[compound_index];
            
            if(atoms_match(ident, compound->identifier->atom)){
                resolved = &compound->base;
                break;
            }
        }
    }
    
    if(!resolved) resolved = (struct ast_type *)ast_table_get(&globals.compound_types, ident);
    
    if(resolved && resolved->kind == AST_enum){
        return ((struct ast_compound_type *)resolved)->enum_underlying_type;
    }
    
    return resolved;
}

func struct ast_declaration *lookup_typedef(struct context *context, struct compilation_unit *compilation_unit, struct token *type_name){
    struct ast_declaration *decl = lookup_declaration(context->current_scope, compilation_unit, type_name->atom);
    if(!decl) return null;
    
    if(decl->kind != IR_typedef) return null;
    
    // @note: Read the type once, as another thread might try to resolve it at the same time.
    struct ast_type *type = atomic_load(struct ast_type *, decl->type);
    
    if(type->kind == AST_unresolved_type){
        // :unresolved_types
        //
        // If we try to lookup a typedef and its an unresolved type, we have to try to resolve its type.
        // This is because otherwise we sleep on the type again when we try to parse the declaration.
        // 
        // On the other hand, we cannot just sleep if the typedef points to an unresolved-unresolved type,
        // as we might be defining another typedef or declaring a pointer or something which never 
        // actually needs the type to be resolved.
        //
        struct ast_type *resolved = lookup_unresolved_type(type);
        if(resolved) decl->type = resolved;
    }
    
    return decl;
}

func void patch_array_size(struct context *context, struct ast_array_type *array_of_unknown_size, smm amount_of_elements, struct token *site){
    assert(amount_of_elements >= 0);
    
    if(amount_of_elements > 0x7fffffff || array_of_unknown_size->element_type->size > 0x7fffffff || 
            (u64)amount_of_elements * (u64)array_of_unknown_size->element_type->size > 0x7fffffff){
        report_error(context, site, "Array size cannot exceed 0x7fffffff.");
        amount_of_elements = 1; // Make sure no overflow occurs, so no UB shenenigans.
    }
    
    array_of_unknown_size->amount_of_elements = amount_of_elements;
    array_of_unknown_size->base.size = amount_of_elements * array_of_unknown_size->element_type->size;
    array_of_unknown_size->base.alignment = array_of_unknown_size->element_type->alignment; // @cleanup: I think there is a way to specify override alignment.
    array_of_unknown_size->is_of_unknown_size = false;
}

func void register_compound_member(struct context *context, struct ast_compound_type *compound, struct token *ident, struct ast_type *type, smm offset_in_type, smm next_member_increment){
    
    if(compound->amount_of_members == compound->current_max_amount_of_members){
        u32 new_max = max_of(2 * compound->current_max_amount_of_members, 8);
        struct compound_member *new_array = push_uninitialized_data(context->arena, struct compound_member, new_max);
        memcpy(new_array, compound->members, sizeof(*compound->members) * compound->current_max_amount_of_members);
        
        compound->current_max_amount_of_members = new_max;
        compound->members = new_array;
    }
    
    u32 index = compound->amount_of_members++;
    
    // Insert the new member.
    compound->members[index].name = ident;
    compound->members[index].type = type;
    compound->members[index].offset_in_type = offset_in_type;
    compound->members[index].next_member_increment = next_member_increment;
}

func void parser_register_declaration_in_scope(struct context *context, struct ast_scope *scope, struct ast_declaration *decl){
    
    // 
    // Grow the declaration table if necessary.
    // Make sure all of the declarations with the same hash stay in the same order.
    // 
    if(2 * scope->amount_of_declarations++ == scope->current_max_amount_of_declarations){
        u32 new_max = max_of(2 * scope->current_max_amount_of_declarations, 8);
        struct ast_declaration **new_table = push_data(context->arena, struct ast_declaration *, new_max);
        
        for(smm old_index = 0; old_index < scope->current_max_amount_of_declarations; old_index++){
            struct ast_declaration *old_entry = scope->declarations[old_index];
            if(!old_entry) continue;
            if(old_entry == (struct ast_declaration *)1) continue; // skip over tombstones.
            
            // Iterate over all entries in the same hash chain as `old_entry`.
            smm old_hash = old_entry->identifier->atom.string_hash;
            for(smm hash_chain_index = 0; hash_chain_index < scope->current_max_amount_of_declarations; hash_chain_index++){
                
                smm old_hash_index = (hash_chain_index + old_hash) & (scope->current_max_amount_of_declarations - 1);
                
                struct ast_declaration *chain_decl = scope->declarations[old_hash_index];
                if(!chain_decl) break; // We have found the end of the chain.
                if(chain_decl == (struct ast_declaration *)1) continue; // skip over tombstones.
                
                // Check if chain_decl has the same hash.
                smm hash = chain_decl->identifier->atom.string_hash;
                if(hash != old_hash) continue;
                
                // Insert `chain_decl` into the new table.
                
                for(smm new_index = 0; new_index < new_max; new_index++){
                    smm index = (new_index + hash) & (new_max - 1);
                    if(!new_table[index]){
                        new_table[index] = chain_decl;
                        break;
                    }
                }
                
                scope->declarations[old_hash_index] = (void *)1;
            }
        }
        
        scope->current_max_amount_of_declarations = new_max;
        scope->declarations = new_table;
    }
    
    int have_reported_warning = 0;
    
    smm hash = decl->identifier->atom.string_hash;
    for(smm table_index = 0; table_index < scope->current_max_amount_of_declarations; table_index++){
        smm index = (table_index + hash) & (scope->current_max_amount_of_declarations - 1);
        
        struct ast_declaration *redecl = scope->declarations[index];
        if(!redecl){
            scope->declarations[index] = decl;
            break;
        }
        
        if(atoms_match(decl->identifier->atom, redecl->identifier->atom)){
            
            if(!have_reported_warning){
                begin_error_report(context);
                report_warning(context, WARNING_shadowing_in_same_scope, decl->identifier, "Declaration hides previous declaration in same scope.");
                report_warning(context, WARNING_shadowing_in_same_scope, redecl->identifier, "... Here is the previous declaration.");
                end_error_report(context);
            }
            
            // From here on, move the redeclaration.
            // We still have to check the atoms match case, as the declarations of the same name have to stay in order.
            scope->declarations[index] = decl;
            decl = redecl;
            have_reported_warning = 1;
        }
    }
}

func struct ast_type *types_are_equal(struct ast_type *wanted, struct ast_type *given);

func struct ast_declaration *register_declaration(struct context *context, struct ast_declaration *decl){
    if(context->should_sleep) return decl;
    struct ast_scope *scope = context->current_scope;
    
    if(scope){
        parser_register_declaration_in_scope(context, scope, decl);
        
        if((warning_enabled[WARNING_shadowing_local] || warning_enabled[WARNING_shadowing_global]) && !(scope->flags & SCOPE_FLAG_is_function_scope) && should_report_warning_for_token(context, decl->identifier)){
            struct ast_declaration *redecl = lookup_declaration(scope->parent, context->current_compilation_unit, decl->identifier->atom);
            
            if(redecl){
                begin_error_report(context);
                if(redecl->flags & DECLARATION_FLAGS_is_global){
                    report_warning(context, WARNING_shadowing_global, decl->identifier, "Declaration hides previous global declaration.");
                    report_warning(context, WARNING_shadowing_global, redecl->identifier, "... Here is the previous global declaration.");
                }else{
                    report_warning(context, WARNING_shadowing_local, decl->identifier, "Declaration hides previous declaration.");
                    report_warning(context, WARNING_shadowing_local, redecl->identifier, "... Here is the previous declaration.");
                }
                end_error_report(context);
            }
        } 
    }else{
        // we are at global scope: register it globally
        
        struct compilation_unit *compilation_unit = context->current_compilation_unit;
        
        int declaration_is_static = compilation_unit_is_static_table_lookup_whether_this_identifier_is_static(compilation_unit, decl->identifier->atom) == IDENTIFIER_is_static;
        struct ast_table *table = declaration_is_static ? &compilation_unit->static_declaration_table : &globals.global_declarations;
        struct ast_declaration *redecl = (struct ast_declaration *)ast_table_add_or_return_previous_entry(table, &decl->kind, decl->identifier);
        
        // @note: if there is a redeclaration this should always return this redeclaraton (the global one, that we can find in the table)
        //        or error in which case whatever.
        
        if(redecl){
            // @cleanup: I think one could cleanup this function really well..
            
            
            if(redecl->type->kind == AST_array_type && decl->type->kind == AST_array_type){
                struct ast_array_type *redecl_type = (struct ast_array_type *)redecl->type;
                struct ast_array_type *decl_type   = (struct ast_array_type *)decl->type;
                
                if(redecl_type->is_of_unknown_size && !decl_type->is_of_unknown_size){
                    
                    // :threading @cleanup: Here we set the size and the amount of elements.
                    // 
                    // Maybe there is a bug where 
                    //     int arr[];
                    //     int arr[3];
                    //     int arr[5];
                    // might go through, as one might go through, after both started in here and then the second one 
                    // set the size and the amount of elements, thus also passing the redeclaration check down below.
                    // I am not gonna handle this right now, as it requires really weird code and I could not think
                    // of a good solution. (maybe compare-and-swap in the correct value for amount of elements?),
                    // but are there races all over the place, where people check if its an array of unknown size?
                    //                                                                                   02.05.2021
                    
                    patch_array_size(context, redecl_type, decl_type->amount_of_elements, redecl->identifier);
                    
                    struct sleeper_table *sleeper_table = &globals.declaration_sleeper_table;
                    if(redecl->flags & DECLARATION_FLAGS_is_static) sleeper_table = &decl->compilation_unit->static_sleeper_table;
                    wake_up_sleepers(sleeper_table, redecl->identifier, SLEEP_on_array_size);
                }
                
                if(decl_type->is_of_unknown_size && !redecl_type->is_of_unknown_size){
                    patch_array_size(context, decl_type, redecl_type->amount_of_elements, decl->identifier);
                }
            }
            
            u64   decl_extended_attributes =   decl->flags & (DECLARATION_FLAGS_is_dllimport | DECLARATION_FLAGS_is_dllexport | DECLARATION_FLAGS_is_selectany | DECLARATION_FLAGS_is_thread_local);
            u64 redecl_extended_attributes = redecl->flags & (DECLARATION_FLAGS_is_dllimport | DECLARATION_FLAGS_is_dllexport | DECLARATION_FLAGS_is_selectany | DECLARATION_FLAGS_is_thread_local);
            
            if(decl_extended_attributes != redecl_extended_attributes){
                
                char *attribute = null;
                
                if((decl_extended_attributes & DECLARATION_FLAGS_is_thread_local) != (redecl_extended_attributes & DECLARATION_FLAGS_is_thread_local)){
                    attribute = "_Thread_local";
                }
                
                if(attribute){
                    begin_error_report(context);
                    report_error(context, decl->identifier, "[%lld] Redeclaration differs in %s attribute.", decl->compilation_unit->index, attribute);
                    report_error(context, redecl->identifier, "[%lld] ... Here was the previous declaration.", redecl->compilation_unit->index);
                    end_error_report(context);
                }else{
                    if((decl_extended_attributes & DECLARATION_FLAGS_is_selectany) != (redecl_extended_attributes & DECLARATION_FLAGS_is_selectany)){
                        attribute = "__declspec(selectany)";
                    }else if((decl_extended_attributes & DECLARATION_FLAGS_is_dllexport) != (redecl_extended_attributes & DECLARATION_FLAGS_is_dllexport)){
                        attribute = "__declspec(dllexport)";
                    }else if((decl_extended_attributes & DECLARATION_FLAGS_is_dllimport) != (redecl_extended_attributes & DECLARATION_FLAGS_is_dllimport)){
                        attribute = "__declspec(dllimport)";
                    }
                    
                    
                    if(attribute){
                        begin_error_report(context);
                        report_warning(context, WARNING_declaration_differs_in_attribute, decl->identifier, "[%lld] Redeclaration differs in %s attribute.", decl->compilation_unit->index, attribute);
                        report_warning(context, WARNING_declaration_differs_in_attribute, redecl->identifier, "[%lld] ... Here was the previous declaration.", redecl->compilation_unit->index);
                        end_error_report(context);
                        
                        redecl->flags |= decl_extended_attributes;
                    }
                    
                    if((decl_extended_attributes & DECLARATION_FLAGS_is_dllimport) != (redecl_extended_attributes & DECLARATION_FLAGS_is_dllimport)) redecl->flags &= ~DECLARATION_FLAGS_is_dllimport;
                }
            }
            
            if(decl->flags & DECLARATION_FLAGS_is_used) redecl->flags |= DECLARATION_FLAGS_is_used;
            if(decl->flags & DECLARATION_FLAGS_is_unused) redecl->flags |= DECLARATION_FLAGS_is_unused;
            
            if(decl->flags & DECLARATION_FLAGS_is_alias){
                struct string alias_target = decl->alias_target;
                
                if(!(redecl->flags & DECLARATION_FLAGS_is_alias)){
                    if(redecl->assign_expr){
                        begin_error_report(context);
                        report_error(context, decl->identifier, "Redeclaration with __attribute__(alias(\"%.*s\")), but the previous declaration was defined.", alias_target.size, alias_target.data);
                        report_error(context, get_initializer_token(redecl), "... Here is the previous declaration defined.");
                        end_error_report(context);
                    }
                    
                    redecl->flags |= DECLARATION_FLAGS_is_alias;
                    redecl->alias_target = alias_target; // @cleanup: I Think there has to be mutex here somewhere.
                }else if(!string_match(alias_target, redecl->alias_target)){
                    begin_error_report(context);
                    report_error(context, decl->identifier, "Redeclaration of with different alias '%.*s'.", alias_target.size, alias_target.data);
                    report_error(context, redecl->identifier, "... Here is the previous declaration with alias '%.*s'.", redecl->alias_target.size, redecl->alias_target.data);
                    end_error_report(context);
                }
            }
            if(redecl->kind == IR_declaration && decl->kind == IR_declaration){
                
                if((redecl->flags & DECLARATION_FLAGS_is_enum_member) && (decl->flags & DECLARATION_FLAGS_is_enum_member)){
                    // if they are both enums with the same value they are fine.
                    assert(redecl->assign_expr);
                    assert(decl->assign_expr);
                    assert(redecl->assign_expr->kind == IR_integer_literal);
                    assert(decl->assign_expr->kind == IR_integer_literal);
                    
                    if(integer_literal_to_bytes(decl->assign_expr) == integer_literal_to_bytes(redecl->assign_expr)){
                        return redecl; // This is fine, we redefine the literal as it self.
                    }else{
                        struct ir_integer_literal *decl_lit   = (struct ir_integer_literal *)decl->assign_expr;
                        struct ir_integer_literal *redecl_lit = (struct ir_integer_literal *)redecl->assign_expr;
                        
                        begin_error_report(context);
                        if(type_is_signed(decl_lit->type)){
                            report_error(context, decl->identifier, "[%lld] Redeclaration of enum value as '%lld'.", decl->compilation_unit->index, (s64)integer_literal_to_bytes(&decl_lit->base));
                        }else{
                            report_error(context, decl->identifier, "[%lld] Redeclaration of enum value as '%llu'.", decl->compilation_unit->index, integer_literal_to_bytes(&decl_lit->base));
                        }
                        if(type_is_signed(decl_lit->type)){
                            report_error(context, redecl->identifier, "[%lld] ... Here was the previous declaration of value '%lld'.", redecl->compilation_unit->index, (s64)integer_literal_to_bytes(&redecl_lit->base));
                        }else{
                            report_error(context, redecl->identifier, "[%lld] ... Here was the previous declaration of value '%llu'.", redecl->compilation_unit->index, integer_literal_to_bytes(&decl_lit->base));
                        }
                        end_error_report(context);
                        return decl;
                    }
                }else if(types_are_equal(redecl->type, decl->type)){
                    
                    // 
                    // @cleanup: How do we handle this eventually...?
                    // 
                    
                    if((redecl->flags & DECLARATION_FLAGS_is_extern) && (decl->flags & DECLARATION_FLAGS_is_static)){
                        redecl->flags |= DECLARATION_FLAGS_is_static;
                    }
                    
                    if((redecl->flags & DECLARATION_FLAGS_is_extern) && !(decl->flags & DECLARATION_FLAGS_is_extern)){
                        redecl->flags &= ~DECLARATION_FLAGS_is_extern;
                        
                        if(decl->flags & DECLARATION_FLAGS_has_no_storage_class_specifier){
                            redecl->flags |= DECLARATION_FLAGS_has_no_storage_class_specifier;
                        }
                    }
                    
                    assert(!decl->assign_expr);
                    return redecl;
                }else{
                    struct string   decl_type = push_type_string(context->arena, &context->scratch,   decl->type);
                    struct string redecl_type = push_type_string(context->arena, &context->scratch, redecl->type);
                    
                    begin_error_report(context);
                    report_error(context, decl->identifier, "[%lld] Redeclaration with mismatching type '%.*s'.", decl->compilation_unit->index, decl_type.size, decl_type.data);
                    report_error(context, redecl->identifier, "[%lld] ... Here is the previous declaration of type '%.*s'.", redecl->compilation_unit->index, redecl_type.size, redecl_type.data);
                    end_error_report(context);
                    return decl;
                }
            }else if(redecl->kind == IR_typedef && decl->kind == IR_typedef){
                if(types_are_equal(redecl->type, decl->type)){
                    return redecl;
                }else{
                    struct string   decl_type = push_type_string(context->arena, &context->scratch,   decl->type);
                    struct string redecl_type = push_type_string(context->arena, &context->scratch, redecl->type);
                    
                    begin_error_report(context);
                    report_error(context, decl->identifier, "[%lld] Redeclaration of typedef with mismatching type '%.*s'.", decl->compilation_unit->index, decl_type.size, decl_type.data);
                    report_error(context, redecl->identifier, "[%lld] ... Here is the previous typedef of type '%.*s'.", redecl->compilation_unit->index, redecl_type.size, redecl_type.data);
                    end_error_report(context);
                    return decl;
                }
            }else if(redecl->kind == IR_function && decl->kind == IR_function){
                struct ast_function *redecl_function = cast(struct ast_function *)redecl;
                struct ast_function *function = cast(struct ast_function *)decl;
                
                if(!types_are_equal(decl->type, redecl->type)){
                    struct string   decl_type = push_type_string(context->arena, &context->scratch,   decl->type);
                    struct string redecl_type = push_type_string(context->arena, &context->scratch, redecl->type);
                    
                    begin_error_report(context);
                    // :Error maybe print compilation units
                    report_error(context, decl->identifier, "[%lld] Redeclaration of function with different type '%.*s'.", decl->compilation_unit->index, decl_type.size, decl_type.data);
                    report_error(context, redecl->identifier, "[%lld] ... Here is the previous declaration with type '%.*s'.", redecl->compilation_unit->index, redecl_type.size, redecl_type.data);
                    end_error_report(context);
                    return decl;
                }
                
                if(function->as_decl.flags & DECLARATION_FLAGS_is_dllexport){
                    if(!(redecl_function->type->flags & DECLARATION_FLAGS_is_dllexport)){
                        redecl_function->as_decl.flags |= DECLARATION_FLAGS_is_dllexport;
                    }
                }
                
                if(redecl_function->as_decl.flags & DECLARATION_FLAGS_is_dllexport){
                    function->as_decl.flags |= DECLARATION_FLAGS_is_dllexport;
                }
                
                return redecl;
            }
            
            char *redecl_kind = "declaration";
            if(redecl->kind == IR_typedef) redecl_kind = "typedef";
            if(redecl->kind == IR_function) redecl_kind = "function";
            
            
            char *decl_kind = "declaration";
            if(decl->kind == IR_typedef) decl_kind = "typedef";
            if(decl->kind == IR_function) decl_kind = "function";
            
            begin_error_report(context);
            report_error(context, decl->identifier, "[%lld] Redeclaration of different kind. It is a %s.", decl->compilation_unit->index, decl_kind);
            report_error(context, redecl->identifier, "[%lld] ... Here is the previous declaration. It is a %s.", redecl->compilation_unit->index, redecl_kind);
            end_error_report(context);
            return decl;
        }
        
        struct sleeper_table *sleeper_table = declaration_is_static ? &compilation_unit->static_sleeper_table : &globals.declaration_sleeper_table;
        
        wake_up_sleepers(sleeper_table, decl->identifier, SLEEP_on_decl);
    }
    return decl;
}

func int parser_register_definition(struct context *context, struct ast_declaration *decl, struct ir *initializer, struct token *initializer_token, struct ast_type *type, struct token *identifier){
    assert(!context->should_sleep);
    assert(!(decl->flags & DECLARATION_FLAGS_is_enum_member));
    
    // @note: Used by functions and declarations as of -03.04.2021, 
    //        its either the initializer or the scope.
    //        
    // assert(!context->current_scope);
    // 
    
    if(decl->flags & DECLARATION_FLAGS_is_intrinsic){
        report_error(context, initializer_token, "Cannot define intrinsic declaration '%.*s'.", decl->identifier->size, decl->identifier->data);
        return 0;
    }
    
    if(atomic_compare_and_swap(&decl->assign_expr, initializer, null) != null){
        // 
        // We failed to set the initializer.
        // 
        if(!(decl->flags & DECLARATION_FLAGS_is_selectany)){
            begin_error_report(context);
            report_error(context, initializer_token, "[%lld] Redefinition of '%.*s'.", context->current_compilation_unit->index, decl->identifier->atom.size, decl->identifier->atom.data);
            report_error(context, get_initializer_token(decl), "[%lld] ... Here is the previous definition.", decl->compilation_unit->index);
            end_error_report(context);
        }
        return 0;
    }else{
        // @note: Hard set the type here, we know that this is the definition, this is necessary for functions
        //        e.g: replace 'int _start(int some_wrong_name)' by 'int _start(int the_right_name)'.
        //        We also use this for arrays of unknown size.
        decl->type = type; 
        decl->compilation_unit = context->current_compilation_unit;
        decl->identifier = identifier;
        return 1;
    }
}

func void register_compound_type(struct context *context, struct ast_type *type, struct token *ident){
    if(context->should_sleep) return;
    
    if(context->current_scope){
        struct ast_type *redecl = lookup_compound_type(context, ident->atom);
        if(redecl){
            // 
            // If its the same type, do not register this one. @cleanup: should we return the other type?
            // 
            if(types_are_equal(redecl, type)) return;
            
            // 
            // Warn on redeclaration at local scope, but still register this.
            // This is necessary, as the following is valid:
            // 
            // struct asd {int a;};
            // 
            // int main(){
            //     struct asd {float b;} redeclaration;
            //     return 0;
            // }
            // 
            
            struct ast_compound_type *compound_type = (struct ast_compound_type *)redecl;
            
            if(should_report_warning_for_token(context, ident)){
                begin_error_report(context);
                report_warning(context, WARNING_shadowing_local, compound_type->identifier, "Redeclaration of type.");
                report_warning(context, WARNING_shadowing_local, ident, "... Here was the previous declaration.");
                end_error_report(context);
            }
        }
        
        struct ast_scope *scope = context->current_scope;
        u32 index = scope->amount_of_compound_types++;
        if(index == scope->current_max_amount_of_compound_types){
            u32 new_max = max_of(2 * scope->current_max_amount_of_compound_types, 8);
            struct ast_compound_type **new_array = push_uninitialized_data(context->arena, struct ast_compound_type *, new_max);
            memcpy(new_array, scope->compound_types, sizeof(scope->compound_types[0])* scope->current_max_amount_of_compound_types);
            scope->current_max_amount_of_compound_types = new_max;
            scope->compound_types = new_array;
        }
        scope->compound_types[index] = cast(struct ast_compound_type *)type;
        
        return;
    }
    
    enum ast_kind *redecl = ast_table_add_or_return_previous_entry(&globals.compound_types, &type->kind, ident);
    
    if(redecl){
        struct ast_compound_type *old = (struct ast_compound_type *)redecl;
        struct ast_compound_type *new = (struct ast_compound_type *)type;
        
        // If we have same token we are the same type so we can. @cleanup: Is this correct?
        if(old->identifier == new->identifier) return;
        
        // 
        // Reallow declarations of the same type.
        // 
        if(types_are_equal((struct ast_type *)redecl, type)) return;
        
        struct token *new_identifier = new->identifier;
        struct token *old_identifier = old->identifier;
        
        begin_error_report(context);
        report_error(context, new_identifier, "[%lld] Mismatching redeclaration of type.", new->compilation_unit->index);
        report_error(context, old_identifier, "[%lld] ... Here was the previous declaration.", old->compilation_unit->index);
        
#if 0
        // @cleanup: This wont work anymore.
        if(new_identifier->file_index == old_identifier->file_index && new_identifier->line == old_identifier->line && new_identifier->column == old_identifier->column){
            // 
            // This is the same token in two different compilation units.
            // Print the types.
            // 
            
            if(old->amount_of_members != new->amount_of_members){
                report_error(context, new_identifier, "> Member count mismatch %lld vs %lld\n", new->amount_of_members, old->amount_of_members);
            }
            
            u32 amount_of_members = old->amount_of_members < new->amount_of_members ? old->amount_of_members : new->amount_of_members;
            
            for(u32 member_index = 0; member_index < amount_of_members; member_index++){
                struct compound_member *old_member = &old->members[member_index];
                struct compound_member *new_member = &new->members[member_index];
                
                if(!atoms_match(old_member->name->atom, new_member->name->atom)){
                    char *postfix = "th";
                    if(member_index == 1) postfix = "st";
                    if(member_index == 2) postfix = "nd";
                    if(member_index == 3) postfix = "rd";
                    
                    report_error(context, old_member->name, "> Name of the %lld%s member mismatches: [%lld] %.*s vs. [%lld] %.*s\n", member_index, postfix, new->compilation_unit->index, new_member->name->size, new_member->name->data, old->compilation_unit->index, old_member->name->size, old_member->name->data);
                    break;
                }
                
                if(!types_are_equal(old_member->type, new_member->type)){
                    struct string new_member_type_string = push_type_string(&context->scratch, &context->scratch, new_member->type);
                    struct string old_member_type_string = push_type_string(&context->scratch, &context->scratch, old_member->type);
                    report_error(context, old_member->name, "> Type mismatch of member %.*s: [%lld] %.*s [%lld] %.*s\n", new_member->name->size, new_member->name->data, new->compilation_unit->index, new_member_type_string.size, new_member_type_string.data, old->compilation_unit->index, old_member_type_string.size, old_member_type_string.data);
                }
            }
        }
#endif
        
        end_error_report(context);
        return;
    }
    
    wake_up_sleepers(&globals.compound_sleeper_table, ident, SLEEP_on_struct);
}

func void parser_emit_memory_location(struct context *context, struct ast_declaration *decl){
    
    if((decl->flags & DECLARATION_FLAGS_is_unnamed) && context->prevent_evaluation_for_dead_code) return;
    
    smm alignment = get_declaration_alignment(decl);
    smm size      = get_declaration_size(decl);
    
    context->current_emit_offset_of_rsp = cast(smm)align_up(context->current_emit_offset_of_rsp, alignment);
    context->current_emit_offset_of_rsp += size;
    
    if(context->current_emit_offset_of_rsp > max_s32){
        report_error(context, decl->identifier, "Too many local variables. At most '0x%x' bytes of stack are allowed.", max_s32);
    }
    
    // :MemoryLocations We currently emit '[rbp - offset]' so we want to return the offset
    //                  AFTER it is incremented.
    decl->offset_on_stack = context->current_emit_offset_of_rsp;
}

//_____________________________________________________________________________________________________________________

#include "parse.c"

//_____________________________________________________________________________________________________________________

#include "elf.c"

//_____________________________________________________________________________________________________________________

#include "emit_x64.c"

//_____________________________________________________________________________________________________________________

#include "explain.c"

//_____________________________________________________________________________________________________________________


func void evaluate_static_initializer__internal(struct context *context, struct ir *initializer, struct ast_declaration *patch_declaration, u8 *data, smm data_size, smm root_offset){
    
    // @cleanup: There has to be a better solution.
    struct token *error_token = get_initializer_token(patch_declaration);
    
    smm initializer_end = 0x80000000;
    
    if(initializer->kind == IR_identifier){
        initializer = &((struct ir_identifier *)initializer + 1)->base;
    }else{
        assert(initializer->kind == IR_compound_literal);
        struct ir_compound_literal *compound_literal = (struct ir_compound_literal *)initializer;
        initializer = &(compound_literal + 1)->base;
        initializer_end = compound_literal->initializer_size;
    }
    
    // 
    // In theory this stack could be infinite:
    // 
    //     1 + (1 + (1 + (1 + (1 + a))))
    // 
    smm ir_stack_size = 0x10;
    struct evaluate_static_initializer_ir_stack_node{
        struct ir *ir;
        smm offset;
        int is_address;
    } *ir_stack = push_uninitialized_data(&context->scratch, struct evaluate_static_initializer_ir_stack_node, ir_stack_size);
    smm ir_stack_at = 0;
    
    struct patch_node *last_initializer_patches = context->local_patch_list.last;
    
    u8 *base = (u8 *)initializer;
    smm ir_offset = 0;
    while(ir_offset < initializer_end){
        struct ir *ir_node = (struct ir *)(base + ir_offset);
        smm start_ir_offset = ir_offset;
        
        switch((enum ir_kind)ir_node->kind){
            
            // 
            // Primary expressions:
            // 
            
            case IR_integer_literal:{
                ir_offset += sizeof(struct ir_integer_literal);
                ir_stack[ir_stack_at].ir = ir_node;
                ir_stack[ir_stack_at].offset = 0;
                ir_stack[ir_stack_at].is_address = 0;
                ir_stack_at++;
            }break;
            case IR_float_literal:{
                ir_offset += sizeof(struct ir_float_literal);
                ir_stack[ir_stack_at].ir = ir_node;
                ir_stack[ir_stack_at].offset = 0;
                ir_stack[ir_stack_at].is_address = 0;
                ir_stack_at++;
            }break;
            case IR_string_literal:{ // @cleanup: mark it as being used?
                ir_offset += sizeof(struct ir_string_literal);
                ir_stack[ir_stack_at].ir = ir_node;
                ir_stack[ir_stack_at].offset = 0;
                ir_stack[ir_stack_at].is_address = 0;
                ir_stack_at++;
                
                // Mark this string literal as being used.
                struct ir_string_literal *string_literal = (struct ir_string_literal *)ir_node;
                sll_push_back(context->string_literals, string_literal);
                context->string_literals.amount_of_strings += 1;
            }break;
            case IR_pointer_literal:{
                ir_offset += sizeof(struct ir_pointer_literal);
                ir_stack[ir_stack_at].ir = ir_node;
                ir_stack[ir_stack_at].offset = 0;
                ir_stack[ir_stack_at].is_address = 0;
                ir_stack_at++;
            }break;
            
            case IR_identifier:{
                struct ir_identifier *identifier = (struct ir_identifier *)ir_node;
                struct ast_declaration *decl = identifier->decl;
                
                // @cleanup: This is currently called from main inside of an error_report.
                //           In the future this should not happen on the main thread and then
                //           we should bring back the error report.
                
                if(!(decl->flags & (DECLARATION_FLAGS_is_global|DECLARATION_FLAGS_is_local_persist))){
                    // begin_error_report(context);
                    report_error(context, /*ir->token*/error_token, "Referencing non-constant variable in constant initializer.");
                    report_error(context, decl->identifier, "... Here is the referenced declaration.");
                    // end_error_report(context);
                    return;
                }
                
                if(decl->flags & DECLARATION_FLAGS_is_thread_local){
                    // begin_error_report(context);
                    report_error(context, /*ir->token*/error_token, "Cannot reference _Thread_local declaration in constant initializer.");
                    report_error(context, decl->identifier, "... Here is the referenced declaration.");
                    // end_error_report(context);
                }
                
                if(decl->flags & DECLARATION_FLAGS_is_dllimport){
                    // begin_error_report(context);
                    if(decl->kind == IR_declaration){
                        report_error(context, /*ir->token*/error_token, "Cannot reference __declspec(dllimport) declaration in constant initializer.");
                        report_error(context, decl->identifier, "... Here is the referenced declaration.");
                    }else if(decl->kind == IR_function){
                        report_warning(context, WARNING_reference_to_dllimport_inserts_stub, /*ir->token*/error_token, "Constant reference of __declspec(dllimport)-function '%.*s' causes a stub to be generated. This causes `==` to potentially produce undesired results.", decl->identifier->size, decl->identifier->data);
                        report_warning(context, WARNING_reference_to_dllimport_inserts_stub, decl->identifier, "... Here is the referenced declaration.");
                        if(!(decl->flags & DECLARATION_FLAGS_need_dllimport_stub_function)) decl->flags |= DECLARATION_FLAGS_need_dllimport_stub_function;
                    }else invalid_code_path;
                    // end_error_report(context);
                }
                
                ir_offset += sizeof(struct ir_identifier);
                ir_stack[ir_stack_at].ir = &decl->base;
                ir_stack[ir_stack_at].offset = 0;
                ir_stack[ir_stack_at].is_address = 0;
                ir_stack_at++;
            }break;
            
            case IR_compound_literal:{
                struct ir_compound_literal *compound_literal = (struct ir_compound_literal *)ir_node;
                
                ir_offset += sizeof(struct ir_compound_literal);
                ir_offset += compound_literal->initializer_size;
                
                struct ir *next_ir = (struct ir *)(base + ir_offset);
                if(next_ir->kind == IR_initializer){
                    struct ir_initializer *initializer_for_offset = (struct ir_initializer *)next_ir;
                    ir_offset += sizeof(*initializer_for_offset);
                    
                    last_initializer_patches = context->local_patch_list.last;
                    
                    smm offset = root_offset + initializer_for_offset->offset;
                    struct ast_type *lhs_type = initializer_for_offset->lhs_type;
                    smm lhs_size = lhs_type->size;
                    assert(offset + lhs_size <= data_size);
                    
                    // Recursively evaluate the compound literal.
                    evaluate_static_initializer__internal(context, ir_node, patch_declaration, data, data_size, offset);
                }else{
                    // Add this compound literal to the list of unnamed global declarations.
                    ast_list_append(&context->global_struct_and_array_literals, context->arena, &compound_literal->decl->kind);
                    
                    ir_stack[ir_stack_at].ir = &compound_literal->decl->base;
                    ir_stack[ir_stack_at].offset = 0;
                    ir_stack[ir_stack_at].is_address = 0;
                    ir_stack_at++;
                }
            }break;
            
            case IR_embed:{
                ir_offset += sizeof(struct ir_embed);
                ir_stack[ir_stack_at].ir = ir_node;
                ir_stack[ir_stack_at].offset = 0;
                ir_stack[ir_stack_at].is_address = 0;
                ir_stack_at++;
            }break;
            
            // 
            // Unary expressions:
            // 
            
            case IR_member:{
                ir_offset += sizeof(struct ir_dot_or_arrow);
                
                struct ir_dot_or_arrow *dot = (struct ir_dot_or_arrow *)ir_node;
                ir_stack[ir_stack_at-1].offset += dot->member->offset_in_type;
            }break;
            
            case IR_load_address:{
                ir_offset += sizeof(struct ir);
                
                ir_stack[ir_stack_at-1].is_address = 1;
            }break;
            case IR_load_address_lhs:{
                ir_offset += sizeof(struct ir);
                
                ir_stack[ir_stack_at-2].is_address = 1;
            }break;
            
            // 
            // Binary expressions:
            // 
            
            case IR_array_subscript:{
                struct ir_subscript *subscript = (struct ir_subscript *)ir_node;
                ir_offset += sizeof(struct ir_subscript);
                ir_stack_at -= 1;
                
                struct ir *index = ir_stack[ir_stack_at].ir;
                
                if(index->kind == IR_integer_literal){
                    ir_stack[ir_stack_at-1].offset += integer_literal_to_bytes((struct ir *)index) * subscript->type->size;
                }else{
                    report_error(context, /*ir->token*/error_token, "Expected a constant in array subscript, when evaluating initializer at compile time.");
                    return;
                }
            }break;
            
            case IR_add: case IR_subtract: case IR_pointer_subtract:{ // @cleanup: Is there a problem with sizing here?
                ir_offset += sizeof(struct ir);
                
                struct ir *binary_rhs = ir_stack[ir_stack_at-1].ir;
                struct ir *binary_lhs = ir_stack[ir_stack_at-2].ir;
                
                struct ir *patch_lhs = 0;
                u64 offset_lhs = 0;
                
                if(ir_stack[ir_stack_at-2].is_address){
                    patch_lhs  = binary_lhs;
                    offset_lhs = ir_stack[ir_stack_at-2].offset;
                }else{
                    if(binary_lhs->kind == IR_pointer_literal){
                        offset_lhs += (u64)((struct ir_pointer_literal *)binary_lhs)->pointer;
                    }else if(binary_lhs->kind == IR_integer_literal){
                        offset_lhs += integer_literal_to_bytes((struct ir *)binary_lhs);
                    }else{
                        goto initializer_not_constant;
                    }
                }
                
                struct ir *patch_rhs = 0;
                u64 offset_rhs = 0;
                
                if(ir_stack[ir_stack_at-1].is_address){
                    patch_rhs  = binary_rhs;
                    offset_rhs = ir_stack[ir_stack_at-1].offset;
                }else{
                    if(binary_rhs->kind == IR_pointer_literal){
                        offset_rhs += (u64)((struct ir_pointer_literal *)binary_rhs)->pointer;
                    }else if(binary_rhs->kind == IR_integer_literal){
                        offset_rhs += integer_literal_to_bytes((struct ir *)binary_rhs);
                    }else{
                        goto initializer_not_constant;
                    }
                }
                
                ir_stack_at -= 1;
                
                u64 offset_in_ir = (ir_node->kind == IR_add) ? offset_lhs + offset_rhs : offset_lhs - offset_rhs;
                
                if(patch_lhs == patch_rhs){
                    // @note: This includes the case where 'patch_lhs == patch_rhs == null'.
                    ir_stack[ir_stack_at-1].ir = 0;
                    ir_stack[ir_stack_at-1].offset = offset_in_ir;
                    ir_stack[ir_stack_at-1].is_address = 1;
                }else if(patch_lhs && patch_rhs){
                    goto initializer_not_constant;
                }else{
                    ir_stack[ir_stack_at-1].ir = patch_lhs ? patch_lhs : patch_rhs;
                    ir_stack[ir_stack_at-1].is_address = 1;
                    ir_stack[ir_stack_at-1].offset = offset_in_ir;
                }
            }break;
            
            case IR_initializer:{
                struct ir_initializer *initializer_for_offset = (struct ir_initializer *)ir_node;
                ir_offset += sizeof(*initializer_for_offset);
                
                last_initializer_patches = context->local_patch_list.last;
                
                ir_stack_at -= 1;
                
                smm offset = root_offset + initializer_for_offset->offset;
                struct ast_type *lhs_type = initializer_for_offset->lhs_type;
                smm lhs_size = lhs_type->size;
                assert(offset + lhs_size <= data_size);
                
                if(ir_stack[ir_stack_at].is_address){
                    // 
                    // We have to emit an absolute patch.
                    smm offset_in_rhs = ir_stack[ir_stack_at].offset;
                    struct ir *rhs = ir_stack[ir_stack_at].ir;
                    
                    if(rhs == null){
                        // This happens for a subtraction with the same patch node.
                        memcpy(data + offset, &offset_in_rhs, lhs_size);
                    }else{
                        emit_patch(context, PATCH_absolute, rhs, offset_in_rhs, patch_declaration, offset, -1);
                    }
                }else{
                    struct ir *rhs = ir_stack[ir_stack_at].ir;
                    assert(rhs);
                    
                    switch((enum ir_kind)rhs->kind){
                        case IR_integer_literal:{
                            u64 value = integer_literal_to_bytes((struct ir *)rhs);
                            // @note: The rhs does not have to fit: if we have 'u8 a = 0xffff;' this only gives a warning.
                            
                            if(lhs_type->kind == AST_bitfield_type){
                                u64 old_value = 0;
                                memcpy(&old_value, data + offset, lhs_type->size);
                                
                                struct ast_bitfield_type *bitfield = cast(struct ast_bitfield_type *)lhs_type;
                                value <<= bitfield->bit_index;
                                
                                u64 mask = ~(((1ull << bitfield->width) - 1) << bitfield->bit_index);
                                u64 new_value = (mask & old_value) | value;
                                memcpy(data + offset, &new_value, lhs_type->size);
                            }else{
                                assert(lhs_type->kind == AST_integer_type || lhs_type->kind == AST_pointer_type || lhs_type->kind == AST_atomic_integer_type);
                                memcpy(data + offset, &value, lhs_type->size);
                            }
                        }break;
                        case IR_pointer_literal:{
                            struct ir_pointer_literal *lit = (struct ir_pointer_literal *)rhs;
                            u8 *value = lit->pointer;
                            memcpy(data + offset, &value, lhs_type->size);
                        }break;
                        
                        case IR_float_literal:{
                            struct ir_float_literal *f = (struct ir_float_literal *)rhs;
                            void *copy_from = &f->_f64;
                            memcpy(data + offset, copy_from, lhs_type->size);
                        }break;
                        
                        case IR_string_literal:{
                            struct ir_string_literal *str = (struct ir_string_literal *)rhs;
                            
                            if(lhs_type->kind != AST_array_type){
                                // This can happen for example for:
                                //      int a = "arst"[0];
                                // We could maybe try to evaluate this expression, but for now I'm going to say its non-constant.
                                // 
                                // @cleanup: Both clang and gcc allow this.
                                goto initializer_not_constant;
                            }
                            
                            struct ast_array_type *lhs_array = (struct ast_array_type *)lhs_type;
                            
                            smm array_size;
                            if(lhs_array->is_of_unknown_size){
                                // We are in an initializer like:
                                // 
                                // struct s{
                                //     char array[];
                                // } arst = {"hello :)"};
                                // 
                                // We have made sure to allocate enough space to hold the initializer.
                                array_size = str->type->size;
                            }else{
                                array_size = lhs_array->amount_of_elements * lhs_array->element_type->size;
                            }
                            
                            // This is the 
                            //      char asd[] = "asd";
                            //      u16  asd[] = L"asd";
                            // case.
                            
                            assert(offset + str->value.size <= data_size); // Make sure at least the string fits.
                            assert(str->value.size <= array_size);
                            
                            memcpy(data + offset, str->value.data, str->value.size);
                            
                            // @cleanup: should we memset the whole "upper" part?
                            if(offset + str->value.size + lhs_array->element_type->size <= array_size){
                                memset(&data[offset + str->value.size], 0, lhs_array->element_type->size); // zero-terminate
                            }
                        }break;
                        
                        case IR_embed:{
                            // We should only be able to initialize 'char []' and 'unsigned char []' with #embed.
                            // But we sadly cannot really check this here, because we made this an initializer 
                            // for the character, which determines the offset.
                            // 
                            // @cleanup: This is all a gross hack, just to get it working.
                            //           We want to rework intialization pretty soon anyway.
                            //           
                            //                                                        23.11.2023
                            struct ir_embed *embed = (struct ir_embed *)rhs;
                            
                            struct string file_data = token_get_string(embed->token);
                            assert(offset + file_data.size <= data_size); // Make sure it fits.
                            
                            memcpy(data + offset, file_data.data, file_data.size);
                        }break;
                        default:{
                            goto initializer_not_constant;
                        }break;
                    }
                }
            }break;
            
            case IR_range_initializer:{
                struct ir_range_initializer *range_initializer = (struct ir_range_initializer *)ir_node;
                ir_offset += sizeof(*range_initializer);
                
                struct patch_node *first_patch_to_copy = last_initializer_patches ? last_initializer_patches->next : context->local_patch_list.first;
                struct patch_node *last_patch_to_copy  = context->local_patch_list.last;
                
                u64 offset = range_initializer->offset;
                u64 stride = range_initializer->stride;
                u64 element_size = range_initializer->type->size;
                u64 element_count = range_initializer->count;
                
                u8 *element_data = push_uninitialized_data(&context->scratch, u8, element_size);
                
                memcpy(element_data, data + offset, element_size);
                
                for(u64 index = 1; index < element_count; index++){
                    memcpy(data + offset + stride * index, element_data, element_size);
                    
                    for(struct patch_node *patch_node = first_patch_to_copy; patch_node; patch_node = patch_node->next){
                        
                        struct patch_node *copy = push_uninitialized_struct(context->arena, struct patch_node);
                        *copy = *patch_node;
                        copy->location_offset_in_dest_declaration += stride * index;
                        
                        sll_push_back(context->local_patch_list, copy);
                        
                        if(patch_node == last_patch_to_copy) break;
                    }
                }
                
                last_initializer_patches = context->local_patch_list.last;
            }break;
            
            case IR_nop:{
                ir_offset += sizeof(struct ir);
            }break;
            case IR_skip:{
                struct ir_skip *ir_skip = (struct ir_skip *)ir_node;
                ir_offset += ir_skip->size_to_skip;
            }break;
            
            
            // Casts that don't change the size are fine.
            case IR_cast_to_pointer:{
                ir_offset += sizeof(struct ir_typed_cast);
            }break;
            
            case IR_cast_to_u64: case IR_cast_to_s64:{
                ir_offset += sizeof(struct ir);
            }break;
            
            // @cleanup: There should probably be handling for IR_skip?
            
            case IR_pop_expression:{
                return;
            }break;
            
            default:{
                initializer_not_constant:;
                // @cleanup: This token sucks. We have to think of something better eventually.
                report_error(context, /*ast->token*/error_token, "Initializer is not a constant.");
                return;
            }break;
        }
        
        assert(start_ir_offset != ir_offset);
        
        if(ir_stack_at >= ir_stack_size){
            assert(ir_stack_at == ir_stack_size);
            
            smm new_ir_stack_size = 2 * ir_stack_size;
            
            struct evaluate_static_initializer_ir_stack_node *new_ir_stack = push_uninitialized_data(&context->scratch, struct evaluate_static_initializer_ir_stack_node, new_ir_stack_size);
            memcpy(new_ir_stack, ir_stack, sizeof(*ir_stack) * ir_stack_size);
            
            ir_stack = new_ir_stack;
            ir_stack_size = new_ir_stack_size;
        }
    }
}

func u8 *evaluate_static_initializer(struct context *context, struct ast_declaration *decl){
    
    smm data_size  = get_declaration_size(decl);
    smm data_align = get_declaration_alignment(decl);
    
    push_zero_align(context->arena, data_align); // @cleanup: Do we need this?
    u8 *data = push_uninitialized_data(context->arena, u8, data_size); // @note: This will be zero-initialized, as we never free from arena.
    
    evaluate_static_initializer__internal(context, decl->assign_expr, decl, data, data_size, 0);
    
    return data;
}


//_____________________________________________________________________________________________________________________
// Writer helpers.
// 

#include "obj_writer.c"
#include "coff_writer.c"

#if (DUMP_OUT_PDB || READ_PDB_AFTER_EMITING_IT || BUILD_PDB_DUMPER)
#include "pdb_dumper.c"
#endif

#if DUMP_OBJ
#include "obj_dumper.c"
#endif


func void init_context(struct context *context, struct thread_info *info, struct memory_arena *arena){
    u64 thread_index = cast(u64)info->thread_index;
    
    context->low_stack_address = &(u8){0};
    
    context->thread_info = info;
    context->arena = arena;
    context->ir_arena = create_memory_arena(giga_bytes(8), 1.0f, mega_bytes(1));
    context->emit_arena = create_memory_arena(giga_bytes(8), 1.0f, mega_bytes(1));
    context->ast_serializer = (s32)(thread_index << 24);
    
    context->pragma_alignment = 16;
    
    context->static_if_stack_capacity = 0x10;
    context->static_if_evaluate_stack = push_data(arena, struct static_if_evaluate_stack_node, context->static_if_stack_capacity);
}

func void reset_context(struct context *context){
    // :reset_context :zero_context :clear_context
    context->current_emit_offset_of_rsp = 0;
    context->current_scope              = null;
    context->current_switch             = null;
    context->current_switch_default_label_token = null;
    context->sleep_on                   = null;
    context->sleeping_ident             = null;
    //context->spill_allocator          = 0; zeroed before every statement anyway
    context->ast_stack_at               = 0;
    context->should_sleep               = false;
    context->should_exit_statement      = false;
    context->error                      = false;
    context->current_compilation_unit   = null;
    context->maybe_in_cast              = null;
    context->in_static_if_condition     = 0;
    context->current_statement_returns_a_value = 0;
    
    context->jump_label_index = 0;
    context->current_break_label = -1;
    context->current_continue_label = -1;
    
    context->statement_expression_index_allocator = 0;
    context->statement_expression_index = 0;
    
    context->goto_list.first = context->goto_list.last = 0;
    context->label_list.first = context->label_list.last = 0;
    
    context->filter_function_index = 0;
    context->prevent_evaluation_for_dead_code = 0;
    
    context->pragma_pack_stack.first = context->pragma_pack_stack.last = null;
}

func void worker_preprocess_file(struct context *context, struct work_queue_entry *work){
    
    struct work_tokenize_file *work_tokenize_file = cast(struct work_tokenize_file *)work->data;
    context->current_compilation_unit = work_tokenize_file->compilation_unit;
    
    if(!globals.cli_options.quiet) print("   [%lld] %.*s\n", context->current_compilation_unit->index, work_tokenize_file->absolute_file_path.size, work_tokenize_file->absolute_file_path.data);
    
    {
        memset(&context->define_table, 0, sizeof(context->define_table));
        
        // 
        // @WARNING: If you ever change the fact, that these buildin defines have the defined token
        //           '&globals.invalid_token', you need to update the code which checks that you
        //           cannot redeclare these.
        // 
        
        struct define_node *defined_builtin = push_struct(&context->scratch, struct define_node);
        defined_builtin->name = atom_for_string(string("defined"));
        defined_builtin->builtin_define_type = BUILTIN_DEFINE_defined;
        defined_builtin->is_builtin = 1;
        defined_builtin->is_function_like = 1;
        defined_builtin->defined_token = &globals.invalid_token;
        register_define(context, defined_builtin);
        
        struct define_node *has_include_builtin = push_struct(&context->scratch, struct define_node);
        has_include_builtin->name = atom_for_string(string("__has_include"));
        has_include_builtin->builtin_define_type = BUILTIN_DEFINE_has_include;
        has_include_builtin->is_builtin = 1;
        has_include_builtin->is_function_like = 1;
        has_include_builtin->defined_token = &globals.invalid_token;
        register_define(context, has_include_builtin);
        
        struct define_node *has_attribute_builtin = push_struct(&context->scratch, struct define_node);
        has_attribute_builtin->name = atom_for_string(string("__has_attribute"));
        has_attribute_builtin->builtin_define_type = BUILTIN_DEFINE_has_attribute;
        has_attribute_builtin->is_builtin = 1;
        has_attribute_builtin->is_function_like = 1;
        has_attribute_builtin->defined_token = &globals.invalid_token;
        register_define(context, has_attribute_builtin);
        
        struct define_node *defined___pragma = push_struct(&context->scratch, struct define_node);
        defined___pragma->name = atom_for_string(string("__pragma"));
        defined___pragma->builtin_define_type = BUILTIN_DEFINE__pragma;
        defined___pragma->is_builtin  = 1;
        defined___pragma->is_function_like  = 1;
        defined___pragma->defined_token = &globals.invalid_token;
        register_define(context, defined___pragma);
        
        struct define_node *defined__Pragma = push_struct(&context->scratch, struct define_node);
        defined__Pragma->name = atom_for_string(string("_Pragma"));
        defined__Pragma->builtin_define_type = BUILTIN_DEFINE__pragma;
        defined__Pragma->is_builtin  = 1;
        defined__Pragma->is_function_like  = 1;
        defined__Pragma->defined_token = &globals.invalid_token;
        register_define(context, defined__Pragma);
        
        struct define_node *defined___FILE__ = push_struct(&context->scratch, struct define_node);
        defined___FILE__->name = atom_for_string(string("__FILE__"));
        defined___FILE__->builtin_define_type = BUILTIN_DEFINE___FILE__;
        defined___FILE__->is_builtin  = 1;
        defined___FILE__->defined_token = &globals.invalid_token;
        register_define(context, defined___FILE__);
        
        struct define_node *defined___LINE__ = push_struct(&context->scratch, struct define_node);
        defined___LINE__->name = atom_for_string(string("__LINE__"));
        defined___LINE__->builtin_define_type = BUILTIN_DEFINE___LINE__;
        defined___LINE__->is_builtin  = 1;
        defined___LINE__->defined_token = &globals.invalid_token;
        register_define(context, defined___LINE__);
        
        struct define_node *defined___COUNTER__ = push_struct(&context->scratch, struct define_node);
        defined___COUNTER__->name = atom_for_string(string("__COUNTER__"));
        defined___COUNTER__->builtin_define_type = BUILTIN_DEFINE___COUNTER__;
        defined___COUNTER__->is_builtin  = 1;
        defined___COUNTER__->defined_token = &globals.invalid_token;
        register_define(context, defined___COUNTER__);
        
        
    }
    sll_clear(context->pragma_once_file_list);
    
    begin_counter(context, tokenize_and_preprocess);
    struct token_array tokenized_file = file_tokenize_and_preprocess(context, work_tokenize_file->absolute_file_path, work_tokenize_file->file_size);
    end_counter(context, tokenize_and_preprocess);
    
    context->current_compilation_unit->tokens = tokenized_file;
    
    if(context->error) return;
    if(tokenized_file.amount == 0) return; // nothing to do if the file is empty
    
    if(globals.preprocessed_file_handle){
        
        if(globals.cli_options.dM){
            char *preprocessed_file_start = (char *)arena_current(&context->scratch);
            
            for(u64 node_index = 0; node_index < context->define_table.nodes_amount; node_index++){
                struct define_node *node = context->define_table.nodes[node_index];
                if(node->builtin_define_type) continue;
                
                push_format_string(&context->scratch, "#define %.*s", node->name.size, node->name.data);
                context->scratch.current -= 1; // @hack: remove the zero-terminator.
                
                if(node->is_function_like){
                    *push_uninitialized_struct(&context->scratch, char) = '(';
                    if(node->arguments.first == null){
                        *push_uninitialized_struct(&context->scratch, char) = ')';
                        *push_uninitialized_struct(&context->scratch, char) = ' ';
                    }else{
                        for(struct define_argument *argument = node->arguments.first; argument; argument = argument->next){
                            if(argument->next){
                                push_format_string(&context->scratch, "%.*s, ", argument->argument.size, argument->argument.data);
                                context->scratch.current -= 1; // @hack: remove the zero-terminator.
                            }else if(node->is_varargs){
                                if(atoms_match(globals.keyword__VA_ARGS__, argument->argument)){
                                    push_format_string(&context->scratch, "...) ");
                                    context->scratch.current -= 1; // @hack: remove the zero-terminator.
                                }else{
                                    push_format_string(&context->scratch, "%.*s...) ", argument->argument.size, argument->argument.data);
                                    context->scratch.current -= 1; // @hack: remove the zero-terminator.
                                }
                            }else{
                                push_format_string(&context->scratch, "%.*s) ", argument->argument.size, argument->argument.data);
                                context->scratch.current -= 1; // @hack: remove the zero-terminator.
                            }
                        }
                    }
                }else{
                    *push_uninitialized_struct(&context->scratch, char) = ' ';
                }
                
                for(struct define_replacement_node *replacement = node->replacement_list.first; replacement; replacement = replacement->next){
                    
                    switch(replacement->kind){
                        case DEFINE_REPLACEMENT_tokens:{
                            struct token_array tokens = replacement->tokens;
                            for(smm index = 0; index < tokens.size; index++){
                                struct token *token = &tokens.data[index];
                                memcpy(push_uninitialized_data(&context->scratch, char, token->size), token->data, token->size);
                            }
                        }break;
                        case DEFINE_REPLACEMENT_argument:{
                            struct define_argument *argument = replacement->argument;
                            memcpy(push_uninitialized_data(&context->scratch, char, argument->argument.size), argument->argument.data, argument->argument.size);
                        }break;
                        case DEFINE_REPLACEMENT_hash:{
                            *push_uninitialized_struct(&context->scratch, char) = '#';
                        }break;
                        case DEFINE_REPLACEMENT_hashhash:{
                            *push_uninitialized_struct(&context->scratch, char) = '#';
                            *push_uninitialized_struct(&context->scratch, char) = '#';
                        }break;
                        invalid_default_case();
                    }
                }
                
                *push_uninitialized_struct(&context->scratch, char) = '\n';
            }
            
            smm preprocessed_file_size = (char *)arena_current(&context->scratch) - preprocessed_file_start;
            smm write_at = 0;
            for(smm read_at = 0; read_at < preprocessed_file_size; read_at++){
                if(preprocessed_file_start[read_at] != '\0'){
                    preprocessed_file_start[write_at++] = preprocessed_file_start[read_at];
                }
            }
            os_file_write(globals.preprocessed_file_handle, preprocessed_file_start, write_at);
            return;
        }
        
        if(globals.cli_options.EP){
            char buffer[0x100];
            int length = snprintf(buffer, sizeof(buffer), "%.*s\n", (int)work_tokenize_file->absolute_file_path.size, work_tokenize_file->absolute_file_path.data);
            
            os_file_write(stderr, buffer, (u32)length);
        }
        
        struct token_location_information last_location = {
            .line = 1,
            .column = 1,
            .file_index = -1,
        };
        struct token *last_token = &globals.invalid_token;
        
        char *preprocessed_file_start = (char *)arena_current(&context->scratch);
        
        for(smm token_index = 0; token_index < tokenized_file.amount; token_index++){
            struct token *token = &tokenized_file.data[token_index];
            struct token_location_information location = get_location_for_token(context->arena, context->current_compilation_unit, token);
            
            if(location.line != last_location.line || location.file_index != last_location.file_index){ 
                
                *push_uninitialized_struct(&context->scratch, char) = '\n';
                if(location.line != last_location.line + 1){
                    *push_uninitialized_struct(&context->scratch, char) = '\n';
                    // @cleanup: lines are still not correct...
                }
                
                
                if(!globals.skip_line_directives && location.file_index != last_location.file_index){
                    char *filename = globals.file_table.data[location.file_index]->absolute_file_path;
                    struct string line_directive = push_format_string(&context->scratch, "#line %u \"%s\"\n", location.line, filename);
                    
                    // @hack: remove the zero-terminator.
                    assert(context->scratch.current == line_directive.data + line_directive.size + 1);
                    context->scratch.current -= 1;
                }
                
                if(location.column){
                    smm amount_of_spaces = location.column-1; // @note: column is one-based;
                    memset(push_uninitialized_data(&context->scratch, char, amount_of_spaces), ' ', amount_of_spaces);
                }
            }else{
                int skip = 0;
                
                if(TOKEN_first_keyword <= last_token->type && last_token->type < TOKEN_one_past_last_keyword && token->type == TOKEN_open_paren) skip = 1;
                if(TOKEN_first_keyword <= last_token->type && last_token->type < TOKEN_one_past_last_keyword && token->type == TOKEN_closed_paren) skip = 1;
                
                if(TOKEN_integer_literal <= last_token->type && last_token->type <= TOKEN_string_literal && token->type == TOKEN_open_paren) skip = 1;
                if(TOKEN_integer_literal <= last_token->type && last_token->type <= TOKEN_string_literal && token->type == TOKEN_closed_paren) skip = 1;
                if(TOKEN_integer_literal <= last_token->type && last_token->type <= TOKEN_string_literal && token->type == TOKEN_comma) skip = 1;
                
                if(last_token->type == TOKEN_identifier && token->type == TOKEN_open_paren) skip = 1;
                if(last_token->type == TOKEN_identifier && token->type == TOKEN_closed_paren) skip = 1;
                
                if(TOKEN_first_keyword <= token->type && token->type < TOKEN_one_past_last_keyword && last_token->type == TOKEN_open_paren) skip = 1;
                if(TOKEN_float_literal <= token->type && token->type < TOKEN_string_literal && last_token->type == TOKEN_open_paren) skip = 1;
                if(token->type == TOKEN_identifier && last_token->type == TOKEN_open_paren) skip = 1;
                
                if(last_token->type == TOKEN_identifier && token->type == TOKEN_comma) skip = 1;
                
                if(last_token->type == TOKEN_open_paren && token->type == TOKEN_closed_paren) skip = 1;
                if(last_token->type == TOKEN_open_paren && token->type == TOKEN_open_paren) skip = 1;
                if(last_token->type == TOKEN_closed_paren && token->type == TOKEN_closed_paren) skip = 1;
                
                if(last_token->type == TOKEN_increment && token->type == TOKEN_identifier) skip = 1;
                if(last_token->type == TOKEN_identifier && token->type == TOKEN_increment) skip = 1;
                if(last_token->type == TOKEN_decrement && token->type == TOKEN_identifier) skip = 1;
                if(last_token->type == TOKEN_identifier && token->type == TOKEN_decrement) skip = 1;
                
                if(last_token->type == TOKEN_times && token->type == TOKEN_times) skip = 1;
                if(last_token->type == TOKEN_times && token->type == TOKEN_identifier) skip = 1;
                
                if(token->type == TOKEN_dot || last_token->type == TOKEN_dot) skip = 1;
                if(token->type == TOKEN_arrow || last_token->type == TOKEN_arrow) skip = 1;
                
                if(token->type == TOKEN_semicolon) skip = 1;
                
                if(!skip) *push_uninitialized_struct(&context->scratch, char) = ' ';
            }
            
            if(token->type == TOKEN_pragma_pack){
                struct string pragma = string("#pragma ");
                memcpy(push_uninitialized_data(&context->scratch, char, pragma.size), pragma.data, pragma.size);
            }
            
            last_token = token;
            last_location = location;
            
            memcpy(push_uninitialized_data(&context->scratch, char, token->size), token->data, token->size);
        }
        *push_uninitialized_struct(&context->scratch, char) = '\n';
        
        smm preprocessed_file_size = (char *)arena_current(&context->scratch) - preprocessed_file_start;
        
        os_file_write(globals.preprocessed_file_handle, preprocessed_file_start, preprocessed_file_size);
        return;
    }
    
    // :chunk the file
    begin_token_array(context, tokenized_file);
    
    // @note: as this just segments the text file into pieces, we require macro expansion to already
    //        have happened.
    
    struct{
        struct work_queue_entry *first;
        struct work_queue_entry *last;
        smm amount;
    } work_queue_entries = zero_struct;
    
    begin_counter(context, chunking);
    while(in_current_token_array(context)){
        
        smm pre_pragma_marker = context->token_at;
        
        // Handle top-level pragma pack
        while(peek_token_eat(context, TOKEN_pragma_pack)){
            parse_and_process_pragma_pack(context);
        }
        
        if(!in_current_token_array(context)) break; // In case there was a pragma pack at the end of the file.
        
        smm start_marker = context->token_at;
        
        b32 is_static = false;
        b32 is_extern = false;
        b32 is_inline = false;
        b32 got_type  = false;
        
        struct token *got_identifier = null;
        
        struct pragma_pack_node *start_pragma_pack_node = context->pragma_pack_stack.first;
        
        // pre-"parse" a global scope entry
        while(in_current_token_array(context)){
            struct token *token = next_token(context); // make sure we make progress
            
            if(TOKEN_first_basic_type <= token->type && token->type <= TOKEN_last_basic_type){
                got_type = true;
            }else if(token->type == TOKEN_enum || token->type == TOKEN_struct || token->type == TOKEN_union){
                
                while(peek_token_eat(context, TOKEN_declspec)){
                    if(peek_token(context, TOKEN_open_paren)){
                        skip_until_tokens_are_balanced(context, null, TOKEN_open_paren, TOKEN_closed_paren, "Unmatched '(' in '__declspec'.");
                    }
                }
                
                peek_token_eat(context, TOKEN_identifier); // skip the name of the struct/enum/union
                if(peek_token(context, TOKEN_open_curly)){
                    struct token *initial_token = next_token(context);
                    
                    u64 count = 1;
                    smm token_at = context->token_at;
                    struct token_array tokens = context->tokens;
                    for(; token_at < tokens.amount; token_at++){
                        struct token *check = tokens.data + token_at;
                        
                        if(check->type == TOKEN_closed_curly){
                            if (--count == 0) break;
                        }else if(check->type == TOKEN_open_curly){
                            count++;
                        }else if(check->type == TOKEN_pragma_pack){
                            context->token_at = token_at + 1;
                            parse_and_process_pragma_pack(context);
                            token_at = context->token_at - 1;
                        }
                    }
                    
                    context->token_at = token_at + 1;
                    
                    if(count){
                        report_error(context, initial_token, "Unmatched '{' in type definition.");
                    }
                }
                
                got_type = true;
                continue;
            }else if(token->type == TOKEN_declspec){
                if(peek_token(context, TOKEN_open_paren)){
                    skip_until_tokens_are_balanced(context, null, TOKEN_open_paren, TOKEN_closed_paren, "Unmatched '(' in '__declspec'.");
                }
            }else if(token->type == TOKEN_static){ 
                is_static = true;
            }else if(token->type == TOKEN_extern){
                is_extern = true;
            }else if(token->type == TOKEN_inline || token->type == TOKEN_forceinline){
                is_inline = true;
            }else if(token->type == TOKEN_noreturn){
                
            }else if(token->type == TOKEN_identifier){
                if(got_type){
                    got_identifier = token;
                    
                    smm capacity = context->current_compilation_unit->is_token_static_table.capacity;
                    smm size = context->current_compilation_unit->is_token_static_table.size;
                    struct is_token_static *is_static_table = context->current_compilation_unit->is_token_static_table.data;
                    
                    // Register this token as 'is_static' in the 'token_to_is_static_table'.
                    if(2 *size + 1  > capacity){
                        struct is_token_static *new_table = push_data(context->arena, struct is_token_static, capacity * 2);
                        
                        // Copy the hash table.
                        for(smm entry_index = 0; entry_index < capacity; entry_index++){
                            if(is_static_table[entry_index].token == null) continue;
                            smm hash = is_static_table[entry_index].token->atom.string_hash;
                            
                            for(smm table_index = 0; table_index < 2 * capacity; table_index++){
                                smm index = (hash + table_index) & (2 * capacity - 1);
                                
                                if(!new_table[index].token){
                                    new_table[index] = is_static_table[entry_index];
                                    break;
                                }
                            }
                        }
                        
                        context->current_compilation_unit->is_token_static_table.data = new_table;
                        context->current_compilation_unit->is_token_static_table.capacity *= 2;
                        
                        capacity *= 2;
                        is_static_table = new_table;
                    }
                    
                    smm hash = token->string_hash;
                    for(smm i = 0; i < capacity; i++){
                        smm index = (hash + i) & (capacity - 1);
                        
                        b32 actually_static = is_static || (!is_extern && is_inline);
                        
                        if(!is_static_table[index].token){
                            is_static_table[index].token = token;
                            is_static_table[index].is_static = actually_static;
                            context->current_compilation_unit->is_token_static_table.size += 1;
                            break;
                        }
                        
                        if(atoms_match(token->atom, is_static_table[index].token->atom)){
                            
                            if(is_static_table[index].is_static){
                                // We are fine, the whatever the declaration was, it is supposed to be static.
                                // @cleanup: What happens with 'inline' exactly?
                            }else if(is_static){
                                // @cleanup: We should probably report all of these, hence we should have a big 'begin_error_report' thing.
                                begin_error_report(context);
                                report_warning(context, WARNING_redefining_declaration_from_extern_to_static, token, "Redefining declaration from external to static.");
                                report_warning(context, WARNING_redefining_declaration_from_extern_to_static, is_static_table[index].token, "... Here is the previous non-static declaration.");
                                end_error_report(context);
                                
                                is_static_table[index].is_static = 1;
                            }else if(is_inline && !is_extern){
                                begin_error_report(context);
                                report_warning(context, WARNING_inline_function_is_implicitly_external, token, "Function declared 'inline' but not 'extern' is implicitly 'extern', because of previous external declaration.");
                                report_warning(context, WARNING_inline_function_is_implicitly_external, is_static_table[index].token, "... Here is the previous declaration.");
                                end_error_report(context);
                            }
                            break;
                        }
                    }
                }else{
                    got_type = true;
                }
            }else if(token->type == TOKEN_equals){
                b32 got_semi = false;
                while(in_current_token_array(context)){
                    struct token *test = next_token(context);
                    
                    if(test->type == TOKEN_open_paren){
                        skip_until_tokens_are_balanced(context, test, TOKEN_open_paren, TOKEN_closed_paren, "Unmatched '(' in global scope initializer.");
                        continue;
                    }
                    if(test->type == TOKEN_open_curly){
                        skip_until_tokens_are_balanced(context, test, TOKEN_open_curly, TOKEN_closed_curly, "Unmatched '{' in global scope initializer.");
                        continue;
                    }
                    if(test->type == TOKEN_open_index){
                        skip_until_tokens_are_balanced(context, test, TOKEN_open_index, TOKEN_closed_index, "Unmatched '[' in global scope initializer.");
                        continue;
                    }
                    
                    if(test->type == TOKEN_comma) break;
                    if(test->type == TOKEN_semicolon){
                        got_semi = true;
                        break;
                    }
                }
                
                got_identifier = null;
                
                // this is a declaration like 'u32 asd = 1;' (ends in assignment)
                if(got_semi) break;
            }else if(token->type == TOKEN_comma){
                got_identifier = null;
            }else if(token->type == TOKEN_semicolon){
                // this is a declaration like 'u32 asd;' (ends in semicolon);
                break;
            }else if(token->type == TOKEN_open_curly){
                // this is a declaration like 'u32 asd(){}'
                
                // Keep track of the pragma stack to report un-ballanced usage.
                struct pragma_pack_node *function_start_pragma_pack_node = context->pragma_pack_stack.first;
                
                // :__FUNCTION__is_resolved_during_chunking
                // 
                // This used to be:
                //    skip_until_tokens_are_balanced(context, token, TOKEN_open_curly, TOKEN_closed_curly);
                // But now we try patching __FUNCTION__ here, so we are doing it manually.
                //                                                                             - 03.10.2021
                struct token *start_token = token;
                u64 count = 1;
                smm token_at = context->token_at;
                struct token_array tokens = context->tokens;
                
                for(; token_at < tokens.amount; token_at++){
                    token = tokens.data + token_at;
                    
                    if(token->type == TOKEN_closed_curly){
                        if (--count == 0) break;
                    }else if(token->type == TOKEN_open_curly){
                        count++;
                    }else if(token->type == TOKEN___func__){
                        if(got_identifier){
                            struct token *function = token;
                            function->type   = TOKEN_string_literal;
                            struct string function_string = push_format_string(context->arena, "\"%.*s\"", got_identifier->size, got_identifier->data);
                            function->data = function_string.data;
                            function->size = (u32)function_string.size;
                        }else{
                            report_syntax_error(context, token, "__FUNCTION__ outside of a function.");
                        }
                    }else if(token->type == TOKEN_pragma_pack){
                        context->token_at = token_at + 1;
                        parse_and_process_pragma_pack(context);
                        token_at = context->token_at - 1;
                    }
                }
                
                context->token_at = token_at + 1;
                
                if(function_start_pragma_pack_node != context->pragma_pack_stack.first){
                    struct token *error_token = got_identifier;
                    if(!error_token) error_token = tokenized_file.data + start_marker;
                    
                    // @cleanup: It feels like we are missing the token that we actually want? (at least if we poped too much).
                    begin_error_report(context);
                    report_error(context, error_token, "Top of pragma pack stack changed within this function. This is not supported. E.g.: int main(){ __pragma(pack(pop)) }");
                    if(function_start_pragma_pack_node) report_error(context, function_start_pragma_pack_node->token, "... This was the pragma responsible for the previous top.");
                    if(context->pragma_pack_stack.first) report_error(context, context->pragma_pack_stack.first->token, "... This is the pragma responsible for the new top.");
                    end_error_report(context);
                }
                
                if(count){
                    report_error(context, start_token, "Unmatched '{' at global scope.");
                }
                
                break;
            }else if(token->type == TOKEN_open_paren){
                // @note: skip the parens for 'int a(int b);'
                //        but don't skip the parens for 'int (a);'
                if(got_identifier){
                    skip_until_tokens_are_balanced(context, token, TOKEN_open_paren, TOKEN_closed_paren, "Unmatched '(' at global scope.");
                }
            }else if(token->type == TOKEN_open_index){
                // this is a declaration like u32 asd[];
                skip_until_tokens_are_balanced(context, token, TOKEN_open_index, TOKEN_closed_index, "Unmatched '[' at global scope.");
            }else if(token->type == TOKEN_static_assert){
                if(peek_token(context, TOKEN_open_paren)){
                    skip_until_tokens_are_balanced(context, 0, TOKEN_open_paren, TOKEN_closed_paren, "Unmatched '(' at global scope.");
                }
            }else if(token->type == TOKEN_pragma_pack){
                parse_and_process_pragma_pack(context);
            }
        }
        
        if(start_pragma_pack_node != context->pragma_pack_stack.first){
            
            int handled = false;
            if(start_pragma_pack_node->next == context->pragma_pack_stack.first){
                // 
                // Stupid hack for stuff like:
                //    
                //    __pragma(pack(push, 1)) struct{int a; int b;} __pragma(pack(pop)) packed_declaration;
                //    
                // Here, for normal splitting, we would have the `__pragma(pack(push, 1))` be handled at gloabal scope, 
                // while the `__pragma(pack(pop))` is included in the global scope entry.
                // Therefore, to even it out, we hack it so that the __pragma(pack(push, 1)) is also included in the declaration.
                // 
                smm pragma_index = start_pragma_pack_node->pack_token - context->tokens.data;
                if(pragma_index >= pre_pragma_marker){
                    start_marker = pragma_index;
                    handled = true;
                }
            }
            
            if(!handled){
                struct token *token = got_identifier;
                if(!token) token = tokenized_file.data + start_marker;
                
                begin_error_report(context);
                report_error(context, token, "Top of pragma pack stack changed within this global scope entry. This is not supported. E.g.: static __pragma(pack(push, 1)) struct{ int a; };");
                if(start_pragma_pack_node) report_error(context, start_pragma_pack_node->token, "... This was the pragma responsible for the previous top.");
                if(context->pragma_pack_stack.first) report_error(context, context->pragma_pack_stack.first->token, "... This is the pragma responsible for the new top.");
                end_error_report(context);
            }
        }
        
        if(context->error) return;
        
        smm end_marker = context->token_at;
        
        struct token_array array = {
            .data = tokenized_file.data + start_marker,
            .size = end_marker - start_marker,
        };
        
#if PRINT_PREPROCESSED_FILE
        {
            //
            // @cleanup: if we actually want to make this a user debugging facillity, this 
            //           should be a nice pretty printer for the code.
            //
            print("\n//____________________________________________________________________________\n\n");
            pretty_print_token_array(context, array);
        }
#endif
        
        struct parse_work *parse_work = push_parse_work(context, array, work_tokenize_file->compilation_unit, /*function = */ null);
        
        struct work_queue_entry *entry = push_uninitialized_struct(context->arena, struct work_queue_entry); // @note: No need to zero, 'arena' never has any non-zero bytes.
        entry->data = parse_work;
        
        sll_push_back(work_queue_entries, entry);
        work_queue_entries.amount++;
    }
    
    end_counter(context, chunking);
    
    if(globals.cli_options.seed){
        struct random_series series = random_series_from_seed(globals.cli_options.seed);
        
        struct{
            struct work_queue_entry *first;
            struct work_queue_entry *last;
        } stacks[0x10] = zero_struct;
        
        for(struct work_queue_entry *it = work_queue_entries.first; it;){
            struct work_queue_entry *next = it->next;
            
            smm index = random_u32(&series) & (array_count(stacks) - 1);
            
            sll_push_front(stacks[index], it);
            it = next;
        }
        
        sll_clear(work_queue_entries);                
        for(smm i = 0; i < array_count(stacks); i++){
            sll_push_back_list(work_queue_entries, stacks[i]);
        }
    }
    
    work_queue_append_list(&globals.work_queue_parse_global_scope_entries, work_queue_entries.first, work_queue_entries.last, work_queue_entries.amount);
    
    assert(!in_current_token_array(context));
}

func void worker_parse_global_scope_entry(struct context *context, struct work_queue_entry *work){
    
    struct parse_work *parse_work = (struct parse_work *)work->data;
    context->current_compilation_unit = parse_work->compilation_unit;
    context->pragma_alignment = parse_work->pragma_alignment;
    
    begin_token_array(context, parse_work->tokens);
    
    if(peek_token(context, TOKEN_semicolon)){
        // allow for empty ';' at global scope @speed, we could detect this above
        report_warning(context, WARNING_extraneous_semicolon, next_token(context), "Extraneous ';' at global scope.");
        assert(!in_current_token_array(context));
        return;
    }
    
    if(peek_token(context, TOKEN_static_assert)){
        struct token *static_assert_token = next_token(context);
        parse_static_assert(context, static_assert_token); // @cleanup: static_assert and sleeping.
        expect_token(context, TOKEN_semicolon, "Expected a ';' after _Static_assert.");
        return;
    }
    
    struct declaration_specifiers specifiers = {0};
    struct declaration_list declaration_list = parse_declaration_list(context, &specifiers);
    if(context->error) return;
    if(context->should_sleep){
        struct token *sleep_on = context->sleep_on;
        work->sleeping_on = context->sleep_on;
        
        parse_work->sleeping_ident = context->sleeping_ident;
        assert(!parse_work->sleeping_ident || parse_work->sleeping_ident->type == TOKEN_identifier);
        
        // @note: this logic needs to match wake_up_sleepers
        struct sleeper_table *sleeper_table = (context->sleep_purpose == SLEEP_on_struct) ? &globals.compound_sleeper_table : &globals.declaration_sleeper_table;
        
        if(context->sleep_purpose != SLEEP_on_struct){
            b32 is_static = compilation_unit_is_static_table_lookup_whether_this_identifier_is_static(context->current_compilation_unit, sleep_on->atom) == IDENTIFIER_is_static;
            if(is_static) sleeper_table = &context->current_compilation_unit->static_sleeper_table;
        }
        
        sleeper_table_add(sleeper_table, work, sleep_on, context->sleep_purpose);
        return;
    }
    
    // might not be the full type e.g. int (*a)
    struct ast_type *lhs_type = declaration_list.type_specifier;
    
    if(!declaration_list.had_declaration){
        // for struct this might be a struct declaration, in which case  we are done.
        if(lhs_type->kind == AST_struct || lhs_type->kind == AST_union){
            struct ast_compound_type *compound = cast(struct ast_compound_type *)lhs_type;
            if(compound->identifier->type != TOKEN_identifier){
                // @cleanup: does this report the error in the wrong spot, if we have:
                //     typedef struct {} asd;
                //     asd;
                report_warning(context, WARNING_does_not_declare_anything, compound->identifier, "Anonymous %s declaration does not declare anything.", compound->base.kind == AST_union ? "union" : "struct");
            }
        }else if(declaration_list.defined_type_specifier && *declaration_list.defined_type_specifier == AST_enum){
            // these are fine. we could exectly check for enum{} I guess
        }else if(declaration_list.type_specifier->kind == AST_unresolved_type){
            // these are fine, we got 'struct unresolved;'
        }else{
            // we got 'u32;'
            report_warning(context, WARNING_does_not_declare_anything, get_current_token_for_error_report(context), "Declaration does not define anything.");
        }
        expect_token(context, TOKEN_semicolon, "Expected a ';' after a type definition at global scope.");
        assert(!in_current_token_array(context));
        
        return;
    }
    
    if(declaration_list.is_function_definition && peek_token_eat(context, TOKEN_open_curly)){
        struct ast_function *function = (struct ast_function *)declaration_list.had_declaration;
        parse_work->tokens.data += context->token_at;
        parse_work->tokens.size -= context->token_at;
        assert(parse_work->tokens.size > 0);
        assert(function->scope);
        
        parse_work->function = function;
        
        work_queue_push_work(context, &globals.work_queue_parse_functions, parse_work);
    }else{
        expect_token(context, TOKEN_semicolon, "Expected ';' after declaration at global scope.");
        if(context->error) return;
        assert(!in_current_token_array(context));
    }
}

func void worker_parse_function(struct context *context, struct work_queue_entry *work){
    
    struct parse_work *parse_work = cast(struct parse_work *)work->data;
    context->current_compilation_unit = parse_work->compilation_unit;
    
    // @WARNING: 'function->base.token' is not necessarly the token you might expect, because predefines
    //           might be first when we register the token. @cleanup: maybe we should adjust the token?
    //           If you want to conditional breakpoint on some line, for now use scope->base.line instead.
    //           Its token is the '{' that begins the body of the function.      16.05.2021
    
    struct ast_function *function = parse_work->function;
    assert(function->kind == IR_function);
    context->current_function = function;
    
    struct ast_function_type *function_type = function->type;
    
    begin_token_array(context, parse_work->tokens);
    
    {   // 
        // Estimate the amount of lines in the function. :function_line_information
        // 
        smm amount_of_lines = 8;
        struct token *first_token = parse_work->tokens.data;
        struct token *last_token = parse_work->tokens.data + parse_work->tokens.size - 1;
        if(first_token->location_index == last_token->location_index){
            amount_of_lines = get_location_for_token(context->arena, context->current_compilation_unit, last_token).line - get_location_for_token(context->arena, context->current_compilation_unit, first_token).line + 1;
        }
        
        function->line_information.data = push_uninitialized_data(context->arena, struct function_line_information, amount_of_lines);
        function->line_information.capacity = amount_of_lines;
        
        // 
        // Set up data to emit line information.
        // 
        context->last_line_pushed = -1;
        context->last_offset_pushed = -1;
        context->function_file_index = token_get_file_index(context->current_compilation_unit, first_token);
    }
    
    struct ast_scope *scope = function->scope;
    context->current_scope = scope;
    
    // :unresolved_types
    //
    // For a function, unresolved arguments and return types are allowed.
    // For example, if there is just a random function declaration at global scope, like:
    //     struct unresolved_return unused_function(struct unresolved_argument argument);
    // This should compile. 
    // This means that we could also have encountered this version of the _first_ and 
    // then later 'struct unresolved_return' and 'struct unresolved_argument' were filled in.
    // Hence, at this point the return type and the arguments might be unresolved and we need to 
    // resolve them here.
    //                                                                      07.02.2023
    
    maybe_resolve_unresolved_type_or_sleep_or_error(context, &function_type->return_type);
    if(context->error) return;
    
    for_ast_list(function_type->argument_list){
        assert(*it->value == IR_declaration);
        struct ast_declaration *decl = (struct ast_declaration *)it->value;
        if(maybe_resolve_unresolved_type_or_sleep_or_error(context, &decl->type)) return;
        
        // Allow missing argument names.
        if(decl->identifier != globals.invalid_identifier_token) register_declaration(context, decl);
    }
    
    function->start_in_ir_arena = arena_current(&context->ir_arena);
    
    if(function_type->flags & FUNCTION_TYPE_FLAGS_is_inline_asm){
        //
        // Special case for __declspec(inline_asm) in this case we only want a single 'ir_asm_block'
        //
        
        struct ir_asm_block *asm_block = push_struct(&context->ir_arena, struct ir_asm_block);
        asm_block->base.kind = IR_asm_block;
        asm_block->token = scope->token;
        
        context->in_inline_asm_function = function->identifier;
        parse_asm_block(context, asm_block);
        context->in_inline_asm_function = null;
        
        if(function_type->return_type != &globals.typedef_void){
            if(asm_block->instructions.last == null || asm_block->instructions.last->memonic != MEMONIC_return_from_inline_asm_function){
                struct string type_string = push_type_string(&context->scratch, &context->scratch, function_type->return_type);
                report_error(context, function->identifier, "__declspec(inline_asm)-function has return type '%.*s' but last instruction was not 'return'.", type_string.size, type_string.data);
            }
            context->current_statement_returns_a_value = 1;
        }
        
        scope->asm_block = asm_block;
        
        for_ast_list(function_type->argument_list){
            struct ast_declaration *decl = cast(struct ast_declaration *)it->value;
            
            if(decl->_times_referenced == 0 && decl->identifier != globals.invalid_identifier_token){
                report_warning(context, WARNING_unused_local_variable, decl->identifier, "Function argument of __declspec(inline_asm)-function is not referenced.");
            }
        }
    }else{
        //
        // Parse the function!
        //
        parse_imperative_scope(context);
    }
    
    if(context->error) return;
    
    assert(!in_current_token_array(context));
    
    parser_scope_pop(context, scope);
    
    for(struct ast_goto *ast_goto = context->goto_list.first; ast_goto; ast_goto = ast_goto->next){
        
        b32 found = false;
        for(struct ast_label *label = context->label_list.first; label; label = label->next){
            
            if(atoms_match(label->ident, ast_goto->ident)){
                found = true;
                
                // note: Allow goto out of an expression statement.
                if(ast_goto->statement_expression_index != label->statement_expression_index && label->statement_expression_index != 0){
                    begin_error_report(context);
                    if(ast_goto->statement_expression_index == 0){
                        report_error(context, ast_goto->token, "goto into ({<statement>})-expression.");
                    }else{
                        report_error(context, ast_goto->token, "goto between ({<statement>})-expressions.");
                    }
                    report_error(context, label->token, "... Here is the label.");
                    end_error_report(context);
                    break;
                }
                
                if(ast_goto->jump){
                    // ast_goto->jump is null if the goto was in a dead expression.
                    // We should only get here, if the goto and label were in the same statement_expression.
                    assert(label->jump_label);
                    ast_goto->jump->label_number = label->jump_label->label_number;
                }
                break;
            }
        }
        
        if(!found){
            report_error(context, ast_goto->token, "'goto' to undefined label '%.*s'.", ast_goto->ident.size, ast_goto->ident.data);
            return;
        }
    }
    
    function->amount_of_jump_labels = context->jump_label_index;
    
    function->stack_space_needed = context->current_emit_offset_of_rsp;
    
    if(!context->current_statement_returns_a_value){
        
        if(atoms_match(function->identifier->atom, globals.keyword_main)){
            // "If the return type of the 'main' function is a type compatible with int, [...]
            //  reaching the } that terminates the main function returns a value of 0."
            if(function_type->return_type == &globals.typedef_s32){
                
                push_s32_literal(context, 0, null);
                push_ir(context, IR_return);
            }
        }else{
            
            if((function_type->flags & FUNCTION_TYPE_FLAGS_is_noreturn) && !(function_type->flags & FUNCTION_TYPE_FLAGS_is_inline_asm)){
                report_warning(context, WARNING_return_in_noreturn_function, get_current_token_for_error_report(context), "Control flow reaching the end of '_Noreturn' function.");
            }else if(function_type->return_type != &globals.typedef_void){
                // 
                // We have reached the end of a non-void function, but there was no return.
                // Report a warning.
                // 
                struct string return_type_string = push_type_string(context->arena, &context->scratch, function_type->return_type);
                report_warning(context, WARNING_missing_return, get_current_token_for_error_report(context), "Function of type '%.*s' must return a value.", return_type_string.size, return_type_string.data);
            }
        }
    }
    
    function->end_in_ir_arena = arena_current(&context->ir_arena);
    
    scope->end_offset = (u32)(function->end_in_ir_arena - function->start_in_ir_arena);
    
    context->current_function = null;
}

func void worker_emit_code(struct context *context, struct work_queue_entry *work){
    struct ast_function *function = (void *)work->data;
    assert(function->kind == IR_function);
    assert(!function->memory_location);
    
    emit_code_for_function(context, function);
    
    for_ast_list(function->static_variables){
        struct ast_declaration *decl = cast(struct ast_declaration *)it->value;
        
        // @cleanup: what if they are not referenced?
        decl->flags |= DECLARATION_FLAGS_is_reachable_from_entry;
        
        assert(!decl->memory_location);
        if(decl->assign_expr){
            decl->memory_location = evaluate_static_initializer(context, decl);
        }
    }
}

func int worker_work(struct context *context, struct work_queue *queue, void (*worker)(struct context *context, struct work_queue_entry *work)){
    struct work_queue_entry *work = work_queue_get_work(queue);
    if(!work) return 0;
    
    struct temporary_memory scratch_temp = begin_temporary_memory(&context->scratch);
    
    reset_context(context);
    
    worker(context, work);
    
    end_temporary_memory(scratch_temp);
    
    if(context->error){
        atomic_store(b32, globals.an_error_has_occurred, true);
    }
    
    atomic_add(&queue->work_entries_in_flight, -1);
    return 1;
}


func u32 work_thread_proc(void *param){
    struct thread_info *info = param;
    
    struct memory_arena main_arena = create_memory_arena(giga_bytes(8), 2.0f, mega_bytes(1));
    
    struct context *context = push_struct(&main_arena, struct context);
    info->context = context;
    init_context(context, info, &main_arena);
    
    begin_counter(context, thread_total);
    
    for(enum compile_stage stage = COMPILE_STAGE_tokenize_files; stage < COMPILE_STAGE_count; stage++){
        
        static struct{
            struct work_queue *queue;
            void (*worker)(struct context *context, struct work_queue_entry *work);
        } stage_data[COMPILE_STAGE_count] = {
            [COMPILE_STAGE_tokenize_files]             = {.queue = &globals.work_queue_tokenize_files,             .worker = worker_preprocess_file },
            [COMPILE_STAGE_parse_global_scope_entries] = {.queue = &globals.work_queue_parse_global_scope_entries, .worker = worker_parse_global_scope_entry },
            [COMPILE_STAGE_parse_function]             = {.queue = &globals.work_queue_parse_functions,            .worker = worker_parse_function },
            [COMPILE_STAGE_emit_code]                  = {.queue = &globals.work_queue_emit_code,                  .worker = worker_emit_code },
        };
        
        while(globals.compile_stage == stage){
            int should_continue = worker_work(context, stage_data[stage].queue, stage_data[stage].worker);
            
            if(!should_continue){
                os_wait_for_event(globals.wake_event);
            }
        }
    }
    
    end_counter(context, thread_total);
    
    return 0;
}


//_____________________________________________________________________________________________________________________
// Setup code needed by main

func struct ast_declaration *register_intrinsic_function_declaration(struct context *context, struct token *token, struct ast_function_type *type){
    
    struct ast_function *declaration = push_uninitialized_struct(context->arena, struct ast_function); // @note: No need to zero, 'arena' never has any non-zero bytes.
    declaration->kind = IR_function;
    declaration->identifier = token;
    declaration->type = type;
    declaration->offset_in_text_section = -1;
    declaration->compilation_unit = &globals.hacky_global_compilation_unit;
    declaration->as_decl.flags |= DECLARATION_FLAGS_is_intrinsic | DECLARATION_FLAGS_is_global;
    
    struct ast_declaration *redecl = (struct ast_declaration *)ast_table_add_or_return_previous_entry(&globals.global_declarations, &declaration->kind, token);
    if(redecl) return redecl;
    
    return &declaration->as_decl;
}


func struct ast_function *get_entry_point_or_error(struct context *context){
    if(globals.an_error_has_occurred) return null;
    
    struct atom entry_point = globals.entry_point_name; // @cleanup: there is no reason for the entry_point to be stored in globals...
    
    struct ast_function *function = cast(struct ast_function *)ast_table_get(&globals.global_declarations, entry_point);
    
    if(!function){
        report_error(context, null, "Error: Specified entry point '%.*s' not found.", entry_point.size, entry_point.data);
        globals.an_error_has_occurred = true;
        os_debug_break();
        return null;
    }
    
    if(function->kind != IR_function){
        report_error(context, function->identifier, "Specified entry point '%.*s' is not a function.", entry_point.size, entry_point.data);
        globals.an_error_has_occurred = true;
        return null;
    }
    
    if(function->as_decl.flags & DECLARATION_FLAGS_is_dllimport){
        report_error(context, function->identifier, "Entry point cannot be '__declspec(dllimport)'.");
        globals.an_error_has_occurred = true;
        return null;
    }
    
    if(function->as_decl.flags & DECLARATION_FLAGS_is_static){
        report_error(context, function->identifier, "Entry point cannot be static.");
        globals.an_error_has_occurred = true;
        return null;
    }
    
    if(function->as_decl.flags & DECLARATION_FLAGS_is_intrinsic){
        report_error(context, function->identifier, "Entry point cannot be an intrinsic function.");
        globals.an_error_has_occurred = true;
        return null;
    }
    
    if(function->type->flags & FUNCTION_TYPE_FLAGS_is_inline_asm){
        report_error(context, function->identifier, "Entry point cannot be declarated __declspec(inline_asm).");
        globals.an_error_has_occurred = true;
        return null;
    }
    
    if(!function->scope){
        report_error(context, function->identifier, "Entry point has to be defined.");
        globals.an_error_has_occurred = true;
        return null;
    }
    
    return function;
}


func void add_system_include_directory(struct memory_arena *arena, struct string absolute, struct string relative, b32 user_specified){
    
    struct string directory_path = concatenate_file_paths(arena, absolute, relative);
    canonicalize_slashes(directory_path);
    if(!path_is_directory((char *)directory_path.data)){
        if(user_specified){
            print("Error: Specified system include directory '%s' is not a directory.\n", directory_path.data);
            os_panic(1);
        }else{
            print("Warning: Implicit system include path '%s' was not found.\n", directory_path.data);
            print("         This means that some system includes will not be found.\n");
            print("         You can specify system includes manually via '-SI <dir>'\n");
            print("         and get rid of this warning by using '-nostdlib'.\n");
            print("                (Sorry CRT support still needs some work).\n");
            return;
        }
    }
    
    // Ignore whether this was unique or not.
    string_list_add_uniquely(&globals.system_include_directories, arena, directory_path);
}

#if _WIN32

#pragma comment(lib, "Advapi32.lib")
__declspec(dllimport) u32 RegOpenKeyExA(HANDLE key, char *sub_key, u32 option, u32 desired_access, HANDLE *out_key);
__declspec(dllimport) u32 RegQueryValueExA(HANDLE key, char *value_name, u32 *reserved, u32 *opt_out_type, u8 *opt_out_data, u32 *opt_out_length);
__declspec(dllimport) u32 RegEnumKeyExA(HANDLE key, u32 index, char *out_sub_key_name, u32 *in_out_sub_key_name_size, u32 *reserved, char *opt_in_out_class, u32 *opt_in_out_class_size, void *last_write_time);
__declspec(dllimport) u32 RegCloseKey(HANDLE key);


// 
// https://learn.microsoft.com/en-us/cpp/porting/upgrade-your-code-to-the-universal-crt?view=msvc-170
// 
struct string find_windows_kits_root_and_sdk_version(struct memory_arena *arena, u64 sdk_version[4]){
    // 
    // Get the Windows 10 SDK root by using the registry.
    // 
    struct string ret = zero_struct;
    
    // @note: Why do we specify this KEY_WOW64_32KEY? Seems like we should not?
    //        It might be that we need this because the microsoft compiler is 32-bit and thus uses 32-bit keys.
    //        But not sure. (But I tested and I need it, as the 64-bit version of the key does not have the `OptionId.DesktopCPPx64`.
    
    HANDLE root_key;
    u32 open_registy_result = RegOpenKeyExA(/*HKEY_LOCAL_MACHINE*/(HANDLE)0x80000002ull, "SOFTWARE\\Microsoft\\Windows Kits\\Installed Roots", 0, /*KEY_QUERY_VALUE*/1 | /*KEY_WOW64_32KEY*/0x0200 | /*KEY_ENUMERATE_SUB_KEYS*/8, &root_key);
    if(open_registy_result != /*ERROR_SUCCESS*/0){
        print("Warning: Could not find Windows 10 SDK.\n");
        return ret;
    }
    
    u8 buffer[/*MAX_PATH*/260 + 1];
    
    u32 length = sizeof(buffer);
    u32 query_KitsRoot10_result = RegQueryValueExA(root_key, "KitsRoot10", NULL, NULL, buffer, &length);
    if(query_KitsRoot10_result != /*ERROR_SUCCESS*/0){
        print("Warning: Could not find Windows 10 SDK.\n");
        return ret;
    }
    buffer[length] = 0;
    
    // Make sure the length is accurate, they might store null-terminators.
    while(length && buffer[length-1] == 0) length -= 1;
    
    // Make sure the path does not end in a slash.
    while(length && (buffer[length-1] == '\\' || buffer[length-1] == '/')) length -= 1;
    
    // 
    // Search for the newest installed version, by iterating the subkeys.
    // 
    //      Installed Roots
    //         > 10.0.17763.0
    //         > 10.0.18362.0
    //         > 10.0.19041.0
    //         > 10.0.20348.0
    // 
    // We remember the one with the highest number.
    // 
    
    u64 highest_version[4] = {0, 0, 0, 0};
    
    char subkey_name[256];
    for(u32 sub_key_index = 0; ; sub_key_index++){
        
        u32 sub_key_length = sizeof(subkey_name);
        u32 enumerate_key_result = RegEnumKeyExA(root_key, sub_key_index, subkey_name, &sub_key_length, null, null, null, null);
        if(enumerate_key_result != /*ERROR_SUCCESS*/0) break;
        
        struct string version_string = {.data = (u8 *)subkey_name, .size = sub_key_length};
        
        u64 subkey_version[4];
        for(u32 index = 0; index < 4; index++){
            struct string number_string = string_eat_until_characters_front(&version_string, ".");
            subkey_version[index] = string_parse_u64(number_string);
            string_eat_characters_front(&version_string, ".");
        }
        
        int is_higher = false;
        for(u32 index = 0; index < 4; index++){
            if(highest_version[index] > subkey_version[index]) break;
            if(highest_version[index] < subkey_version[index]) {
                is_higher = true;
                break;
            }
        }
        
        if(!is_higher) continue;
        
        // 
        // Check whether or not this sdk installation has `OptionId.DesktopCPPx64`.
        // 
        
        struct string value_string = string("\\Installed Options");
        
        if(value_string.size + sub_key_length + 1 >= sizeof(subkey_name)) continue; // This should never happen... Whatever.
        
        memcpy(subkey_name + sub_key_length, value_string.data, value_string.size + /*zero-terminator*/1);
        
        HANDLE option_key;
        u32 open_option_key_result = RegOpenKeyExA(root_key, subkey_name, 0, /*KEY_QUERY_VALUE*/1 | /*KEY_WOW64_32KEY*/0x0200, &option_key);
        if(open_option_key_result != /*ERROR_SUCCESS*/0) continue;
        
        u32 x64_option = 0;
        u32 x64_option_length = sizeof(x64_option);
        u32 query_x64_option_result = RegQueryValueExA(option_key, "OptionId.DesktopCPPx64", NULL, NULL, (u8 *)&x64_option, &x64_option_length);
        RegCloseKey(option_key);
        if(query_x64_option_result != /*ERROR_SUCCESS*/0 || !x64_option) continue;
        
        // This version was higher, save it.
        for(u32 index = 0; index < 4; index++) highest_version[index] = subkey_version[index];
    }
    
    RegCloseKey(root_key);
    
    for(u32 index = 0; index < 4; index++) sdk_version[index] = highest_version[index];
    return push_zero_terminated_string_copy(arena, create_string(buffer, length));
}
#endif

int system(const char *);

func struct string makefile_quote(struct memory_arena *arena, struct string target){
    
    u8 *quoted = push_data(arena, u8, 2 * target.size + 1);
    u64 size = 0;
    u64 slashes = 0;
    
    for(smm index = 0; index < target.size; index++){
        u8 c = target.data[index];
        
        if(c == '\\'){
            quoted[size++] = c;
            slashes += 1;
            continue;
        }else if(c == ' ' || c == '\t'){
            for(u64 slash_index = 0; slash_index < slashes; slash_index++){
                quoted[size++] = '\\';
            }
            quoted[size++] = '\\';
        }
        
        slashes = 0;
        
        if(c == '$')  quoted[size++] = '$';
        if(c == '#')  quoted[size++] = '\\';
        
        quoted[size++] = c;
    }
    
    return (struct string){.data = quoted, .size = size};
}

int resolve_used_alias_declaration(struct context *context, struct ast_declaration *initial_declaration){
    struct ast_declaration *previous_target = initial_declaration;
    struct ast_declaration *target = null;
    
    struct declaration_reference_node *node = push_struct(context->arena, struct declaration_reference_node);
    node->token = initial_declaration->identifier;
    
    while(1){
        // The previous alias was used.
        previous_target->flags |= DECLARATION_FLAGS_is_reachable_from_entry;
        previous_target->referenced_declarations.first = node;
        previous_target->referenced_declarations.last  = node;
        
        struct atom alias_target = atom_for_string(previous_target->alias_target);
        target = lookup_declaration(/*global scope*/null, previous_target->compilation_unit, alias_target);
        if(!target){
            // :Error this should have a better token.
            report_error(context, previous_target->identifier, "Declaration hat __attribute__((alias(\"%.*s\"))), but '%.*s' was never defined.", alias_target.size, alias_target.data, alias_target.size, alias_target.data);
            break;
        }
        
        if(!types_are_equal(target->type, previous_target->type)){
            // @Hmm: We are in a giant error report.
            report_error(context, previous_target->identifier, "Declaration has __attribute__((alias(\"%.*s\")))  with mismatching type.", alias_target.size, alias_target.data);
            report_error(context, target->identifier, "... Here is the alias-declaration.");
            target = null;
            break;
        }
        
        if(!(target->flags & DECLARATION_FLAGS_is_alias)){
            if(!(target->assign_expr || (target->kind == IR_declaration && !(target->flags & (DECLARATION_FLAGS_is_extern | DECLARATION_FLAGS_is_dllimport))))){
                report_error(context, previous_target->identifier, "__attribute__((alias(\"%.*s\"))) target must be defined in this translation unit.", alias_target.size, alias_target.data);
                report_error(context, target->identifier, "... Here is the undefined target declaration.");
            }
            break;
        }
        
        previous_target = target;
    }
    
    node->declaration = target;
    
    return target != null;
}

int main(int argc, char *argv[]){
    
    if(argc == 1){
        // If we get invoked with only 'hlc' print the usage.
        print("Usage: %s [option...] filename...\n", argv[0]);
        print("For more information see '%s --help'.\n", argv[0]);
        return 0;
    }
    
    
    u64 begin_cycle_time = __rdtsc();
    f64 begin_time = os_get_time_in_seconds();
    
    f64 stage_one_tokenize_and_preprocess_time = 0.0;
    f64 stage_two_parsing_time = 0.0;
    f64 stage_three_emit_code_time = 0.0;
    f64 stage_four_linking = 0.0;
    
    struct context *context = &(struct context)zero_struct;
    begin_counter(context, total);
    begin_counter(context, startup);
    
    struct memory_arena _arena = create_memory_arena(giga_bytes(64), 2.0f, mega_bytes(1));
    struct memory_arena *arena = &_arena;
    
    context->arena = arena;
    
    struct string working_directory = os_get_working_directory(arena);
    
    globals.working_directory = push_string_copy(arena, working_directory);
    canonicalize_slashes(working_directory);
    
    struct string compiler_path = os_get_executable_path(arena);
    
    globals.compiler_path = push_string_copy(arena, compiler_path);
    canonicalize_slashes(compiler_path);
    
    // 
    // Parse the command line arguments.
    // 
    
    int cli_parse_options_success = cli_parse_options(&globals.cli_options, arena, argc-1, argv+1);
    if(!cli_parse_options_success) return 1;
    
    
    if(globals.cli_options.version){
        print("Headerless-C-Compiler 11.4.0\n");
#ifndef _WIN32
        print("We have to say \"Free Software Foundation\" for Meson to think we are GCC.\n");
#endif
        return 0;
    }
    
    if(globals.cli_options.dumpversion){
        print("11\n");
        return 0;
    }
    
    if(globals.cli_options.dumpmachine){
        print("x86_64-linux-gnu\n");
        return 0;
    }
    
    int disable_file_extention_warning = 0;
    if(globals.cli_options.language.data){
        if(string_match(globals.cli_options.language, string("c"))){
            disable_file_extention_warning = 1;
        }else{
            print("Error: Specified language is not \"c\".");
            return 1;
        }
    }
    
    // 
    // Check some random arguments.
    // 
    
    if(globals.cli_options.seed_specified && globals.cli_options.seed == 0){
        globals.cli_options.seed = __rdtsc(); // @cleanup: Maybe get some better "random" here?
    }
    
    if(globals.cli_options.EP) globals.cli_options.quiet = 1;
    
    #if 0
    // @cleanup: Warn when we compile to an .exe that none of these options are valid.
    if(globals.cli_options.MD + globals.cli_options.MDd + globals.cli_options.MT + globals.cli_options.MTd > 1){
        print("Error: More than one of the command line options /MD /MDd /MT /MTd are specified.\n");
        return 1;
    }
    #endif
    
    // 
    // Deduce the files we have to parse.
    // The files parsed in are expected to be '.c', '.lib', '.obj', '.dll', '.exe',
    // with '.obj', '.dll' and '.exe' not yet supported.
    // 
    
    struct{
        struct work_queue_entry *first;
        struct work_queue_entry *last;
        smm amount;
    } files_to_parse = zero_struct;
    
    struct string_list object_files = {0};
    
    for(struct string_list_node *file_name_node = globals.cli_options.files.list.first; file_name_node; file_name_node = file_name_node->next){
        
        struct string path = file_name_node->string;
        
        struct string extension = get_file_extension(path);
        
        // 
        // If the file is not a source file, we should use the libraries paths to find the library file.
        // Hence, in this loop we don't want to handle it in any way.
        // 
        if(string_match(extension, string(".lib")) || string_match(extension, string(".so")) || string_contains(strip_file_path(path), string(".so."))){
            add_specified_library(arena, path, null);
            continue;
        }else if(string_match(extension, string(".a"))){
            // Static archives are passed directly to the linker driver below.
            canonicalize_slashes(path);
            if(!path_is_absolute(path)) path = concatenate_file_paths(arena, working_directory, path);
            add_specified_library(arena, path, null);
            continue;
        }else if(string_match(extension, string(".obj")) || string_match(extension, string(".o"))){
            // @hack: This is a hack to handle linking for now.
            //        We set the output file type to obj and then call into link.exe.
            globals.output_file_type = OUTPUT_FILE_obj;
            
            string_list_postfix(&object_files, arena, path);
            continue;
        }else if(string_match(extension, string(".dll")) || string_match(extension, string(".exe"))){
            print("Error: Currently linking to %.*s files is not implemented.\n", extension.size, extension.data);
            return 1;
        }else if(string_match(extension, string(".res")) || string_match(extension, string(".rc"))){
            print("Warning: Ignoring resource file '%.*s'.\n", path.size, path.data);
            continue;
        }
        
        b32 contains_wildcard = path_contains_wildcard(path);
        
        // 
        // Normalize the path to be an absolute file path.
        // 
        canonicalize_slashes(path);
        
        if(!path_is_absolute(path)){
            path = concatenate_file_paths(arena, working_directory, path);
        }
        
        if(contains_wildcard){
            // 
            // If there is a wildcard, include all files that match the wildcard.
            // 
            
            struct os_file_iterator file_iterator = os_file_iterator_initialize((char *)path.data);
            
            if(!os_file_iterator_valid(&file_iterator)){
                print("Error: Specified path '%.*s' does not exist.\n", path.size, path.data);
                return 1;
            }
            
            // @note: From my tests, it seems like the wild character needs to be in the filename 
            //        for FindFirstFileA to succeed.
            struct string path_without_file = strip_file_name(path);
            
            do{
                struct string file_name = os_file_iterator_get(&file_iterator);
                struct string file_path = concatenate_file_paths(arena, path_without_file, file_name);
                
                if(path_is_directory((char *)file_path.data)) continue;
                
                extension = get_file_extension(file_path); // re-get the extension as it might have changed in case of wild-cards.
                
                struct os_file file = os_load_file((char *)file_path.data, 0, 0);
                if(file.file_does_not_exist){
                    print("Error: File '%.*s' could not be loaded.\n", file_path.size, file_path.data);
                    return 1;
                }
                
                if(!string_match(extension, string(".c")) && !string_match(extension, string(".h"))){
                    print("Warning: Input file '%.*s' has uncanonical file extension. File is treated as c-file.\n", file_path.size, file_path.data);
                }
                
                struct work_tokenize_file *work = push_struct(arena, struct work_tokenize_file);
                work->absolute_file_path = file_path;
                work->file_size = file.size;
                
                struct work_queue_entry *work_entry = push_struct(arena, struct work_queue_entry);
                work_entry->data  = work;
                
                sll_push_back(files_to_parse, work_entry);
                files_to_parse.amount += 1;
                
            }while(os_file_iterator_next(&file_iterator));
        }else{
            
#ifdef FUZZING
            struct os_file file = os_load_file_fuzzing((char *)path.data, 0, 0);
#else
            struct os_file file = os_load_file((char *)path.data, 0, 0);
#endif       
            
            
            if(file.file_does_not_exist){
                print("Error: Specified input file '%.*s' does not exist.\n", path.size, path.data);
                os_debug_break();
                return 2;
            }
            
            if(!disable_file_extention_warning){
                if(!string_match(extension, string(".c")) && !string_match(extension, string(".h"))){
                    print("Warning: Input file '%.*s' has uncanonical file extension. File is treated as c-file.\n", path.size, path.data);
                }
            }
            
            struct work_tokenize_file *work = push_struct(arena, struct work_tokenize_file);
            work->absolute_file_path = path;
            work->file_size = file.size;
            
            struct work_queue_entry *work_entry = push_struct(arena, struct work_queue_entry);
            work_entry->data  = work;
            
            sll_push_back(files_to_parse, work_entry);
            files_to_parse.amount += 1;
        }
    }
    
    if(globals.cli_options.add_stdin){
        
        struct work_tokenize_file *work = push_struct(arena, struct work_tokenize_file);
        work->absolute_file_path = string("-");
        work->file_size = 0;
        
        struct work_queue_entry *work_entry = push_struct(arena, struct work_queue_entry);
        work_entry->data = work;
        
        sll_push_back(files_to_parse, work_entry);
        files_to_parse.amount += 1;
    }
    
    if(sll_is_empty(files_to_parse)){
        
        if(!sll_is_empty(object_files.list) || globals.cli_options.Wl.list.first){
            struct string_list command = {0};
            
            
#ifdef _WIN32
            string_list_postfix_no_copy(&command, arena, string("link.exe"));
#else
            string_list_postfix_no_copy(&command, arena, string("ld"));
            
            // 
            // '-Wl,' arguments are a comma separated list of linker options.
            // Split them into individual arguments so that options taking a value
            // (like '-soname libcurl.so.4') are passed as two tokens to ld.
            // 
            for(struct string_list_node *linker_option = globals.cli_options.Wl.list.first; linker_option; linker_option = linker_option->next){
                struct string options = linker_option->string;
                smm start = 0;
                for(smm index = 0; index <= options.size; index++){
                    if(index == options.size || options.data[index] == ','){
                        if(index > start){
                            string_list_postfix_no_copy(&command, arena, push_format_string(arena, " \"%.*s\"", (int)(index - start), options.data + start));
                        }
                        start = index + 1;
                    }
                }
            }
            
            if(sll_is_empty(object_files.list)){
                // 
                // system() returns a wait status on POSIX, not the exit code but some wait status.
                // 
                int status = system((char*)string_list_flatten(command, arena).data);
                if(status == -1) return 1;
                if(WIFEXITED(status)) return WEXITSTATUS(status);
                return 1;
            }
            
            if(globals.cli_options.relocatable){
                // A relocatable link (-r) keeps only the objects and archives.
                // crt files, the dynamic linker, and libc do not belong in it.
                string_list_postfix_no_copy(&command, arena, string(" -r"));
            }else{
                string_list_postfix_no_copy(&command, arena, string(" --eh-frame-hdr"));
                
                if(globals.cli_options.shared){
                    string_list_postfix_no_copy(&command, arena, string(" -shared"));
                }else if(!globals.cli_options.no_stdlib){
                    string_list_postfix_no_copy(&command, arena, string(
                            " /usr/lib/x86_64-linux-gnu/Scrt1.o"
                            " -dynamic-linker /lib64/ld-linux-x86-64.so.2"
                            ));
                }
                
                if(!globals.cli_options.no_stdlib){
                    // This awefulness needs to exist here for now, because for shared objects, 
                    // it defines a __dso_handle that is used by the runtime to call exit handlers.
                    // This is necessary even for C, as atexit stuff needs to happen.
                    // In the future, we should maybe provide our own definitions of the __dso_handle,
                    // as well as a .fini_array entry that calls __cxa_finalize(__dso_handle).
                    string_list_postfix_no_copy(&command, arena, string(" /usr/lib/gcc/x86_64-linux-gnu/11/crtbeginS.o"));
                }
            }
#endif
            
            for(struct string_list_node *object_file = object_files.list.first; object_file; object_file = object_file->next){
                string_list_postfix_no_copy(&command, arena, push_format_string(arena, " \"%.*s\"", object_file->string.size, object_file->string.data));
            }
            
#ifndef _WIN32
            
            for(struct specified_library *library = globals.specified_libraries.first; library; library = library->next){
                string_list_postfix_no_copy(&command, arena, push_format_string(arena, " \"%.*s\"", library->library_path.size, library->library_path.data));
            }
            
            for(struct string_list_node *library_path = globals.cli_options.LIBPATH.list.first; library_path; library_path = library_path->next){
                string_list_postfix_no_copy(&command, arena, push_format_string(arena, " -L\"%.*s\"", library_path->string.size, library_path->string.data));
            }
            
            // The GCC runtime libraries (libgcc.a) live in the GCC installation
            // directory, which is not on ld's default search path. The crt paths
            // above already assume this directory.
            string_list_postfix_no_copy(&command, arena, string(" -L/usr/lib/gcc/x86_64-linux-gnu/11"));
            
            for(struct string_list_node *library = globals.cli_options.l.list.first; library; library = library->next){
                string_list_postfix_no_copy(&command, arena, push_format_string(arena, " -l%.*s", library->string.size, library->string.data));
            }
            
            if(globals.cli_options.out.data){
                // @cleanup: windows?
                string_list_postfix_no_copy(&command, arena, push_format_string(arena, " -o \"%.*s\"", globals.cli_options.out.size, globals.cli_options.out.data));
            }
            
            if(!globals.cli_options.relocatable && !globals.cli_options.no_stdlib){
                string_list_postfix_no_copy(&command, arena, string(" -lc"));
                string_list_postfix_no_copy(&command, arena, string(" /usr/lib/gcc/x86_64-linux-gnu/11/crtendS.o"));
            }
#endif
            // 
            // @hack: To allow hlc.exe to be used as a linker, we check if only object files are specified
            //        and just call into system. In the future, we should just be a linker :)
            // 
            
#ifdef _WIN32
            return system((char*)string_list_flatten(command, arena).data);
#else
            // 
            // system() returns a wait status on POSIX, not the exit code but some wait status.
            // 
            int status = system((char*)string_list_flatten(command, arena).data);
            if(status == -1) return 1;
            if(WIFEXITED(status)) return WEXITSTATUS(status);
            return 1;
#endif
        }
        
        print("Error: No input files specified.\n");
        return 0;
    }
    
#if PRINT_COMMAND_LINE
    if(!globals.cli_options.quiet){
        print("\n");
        print("command line is: \n    ");
        for(int i = 0; i < argc; i++){
            print("%s ", argv[i]);
        }
        print("\n");
        print("\n");
    }
#endif
    
#ifndef _WIN32
    // 
    // Only enable the debugger check once we know that we are not acting as a
    // linker driver. PTRACE_TRACEME interferes with spawning the system linker.
    // 
    if(ptrace(PTRACE_TRACEME, 0, NULL, 0) == -1) __is_debugger_present = 1;
#endif
    
    if(!sll_is_empty(object_files.list)){
        print("Error: Currently linking to .obj files are not implemented.\n");
        return 1;
    }
    
    {
        // 
        // Try to determine the `output_file_type` from the options.
        // 
        if(globals.cli_options.dll && globals.cli_options.obj){
            print("Error: Found both the -DLL and the -OBJ command line options.\n");
            return 1;
        }
        
        // Check the arguments that hard-set the file type.
        if(globals.cli_options.dll) globals.output_file_type = OUTPUT_FILE_dll;
        if(globals.cli_options.obj){
#ifdef _WIN32
            globals.output_file_type = OUTPUT_FILE_obj;
#else
            globals.output_file_type = OUTPUT_FILE_elf;
#endif
        }
        
        // Check the output string.
        if(globals.output_file_type == OUTPUT_FILE_unset && globals.cli_options.out.data){
            struct string output_extension = get_file_extension(globals.cli_options.out);
            // if(string_match(output_extension, string(".exe"))) globals.output_file_type = OUTPUT_FILE_exe; treat this as default, on linux it should produce elf. Meson needs this. In the future this should be target tripple stuff anyway.
            if(string_match(output_extension, string(".dll"))) globals.output_file_type = OUTPUT_FILE_dll;
            if(string_match(output_extension, string(".obj"))) globals.output_file_type = OUTPUT_FILE_obj;
            if(string_match(output_extension, string(".efi"))) globals.output_file_type = OUTPUT_FILE_efi;
            if(string_match(output_extension, string(".elf"))) globals.output_file_type = OUTPUT_FILE_elf;
            if(string_match(output_extension, string(".o"))){
                globals.output_file_type = OUTPUT_FILE_elf;
                globals.cli_options.obj = 1;
            }
        }
        
        // A no_entry file ought to be a dll.
        if(globals.output_file_type == OUTPUT_FILE_unset && globals.cli_options.no_entry) globals.output_file_type = OUTPUT_FILE_dll;
        
#ifndef _WIN32
        if(globals.output_file_type == OUTPUT_FILE_unset) globals.output_file_type = OUTPUT_FILE_elf;
#endif
    }
    
    
    // Infer the default calling convention from the file type. 
    // @cleanup: really it should be the operating system.
    globals.default_calling_convention = (globals.output_file_type == OUTPUT_FILE_elf) ? CALLING_CONVENTION_system_V : CALLING_CONVENTION_windows_x64;
    
    // Try to infer the subsystem.
    globals.subsystem = globals.cli_options.subsystem;
    if(globals.subsystem == 0 && globals.output_file_type == OUTPUT_FILE_dll) globals.subsystem = SUBSYSTEM_windows;
    
    if(globals.cli_options.entry.data && globals.cli_options.no_entry){
        print("Error: Found option '-no_entry' and option '-entry %.*s'.\n", globals.cli_options.entry.size, globals.cli_options.entry.data);
        return 1;
    }
    
    globals.compile_to_object = globals.output_file_type == OUTPUT_FILE_obj || (globals.output_file_type == OUTPUT_FILE_elf && globals.cli_options.obj); 
    
    if(globals.compile_to_object) globals.cli_options.no_entry = 1;
    
    int no_standard_library = globals.cli_options.no_stdlib;
    
    globals.library_paths = globals.cli_options.LIBPATH;
    string_list_add_uniquely(&globals.library_paths, arena, working_directory);
    
#if _WIN32
    
    u64 sdk_version[4];
    struct string windows_kits_path = find_windows_kits_root_and_sdk_version(arena, sdk_version);
    
    struct string um_library_path   = push_format_string(arena, "%.*s\\Lib\\%llu.%llu.%llu.%llu\\um\\x64\\",   windows_kits_path.size, windows_kits_path.data, sdk_version[0], sdk_version[1], sdk_version[2], sdk_version[3]);
    struct string ucrt_library_path = push_format_string(arena, "%.*s\\Lib\\%llu.%llu.%llu.%llu\\ucrt\\x64\\", windows_kits_path.size, windows_kits_path.data, sdk_version[0], sdk_version[1], sdk_version[2], sdk_version[3]);
    
    // @note: For now we always add the library paths, even if 'no_standard_library'.
    // @cleanup: There is no reason for library_paths to be global anymore.
    string_list_add_uniquely(&globals.library_paths, arena, um_library_path);
    string_list_add_uniquely(&globals.library_paths, arena, ucrt_library_path);
    
    // Process the -l options.
    for(struct string_list_node *library_node = globals.cli_options.l.list.first; library_node; library_node = library_node->next){
        add_specified_library(arena, library_node->string, null);
    }
    
    if(!globals.compile_to_object && !no_standard_library){
        struct string ucrt_lib_path = push_format_string(arena, "%.*s\\ucrt.lib", ucrt_library_path.size, ucrt_library_path.data);
        add_specified_library(arena, ucrt_lib_path, null);
        
        int ucrt_load_error = os_load_file((char *)ucrt_lib_path.data, null, 0).file_does_not_exist;
        if(ucrt_load_error){
            // :Error mention Windows sdk.
            print("Error: Could not load '%.*s'.\n", ucrt_lib_path.size, ucrt_lib_path.data);
            print("       To compile without dynamically linking to the CRT, use \n");
            print("       the command-line option '-nostdlib'.\n");
            return 1;
        }
        
        struct string kernel32_lib_path = push_format_string(arena, "%.*s\\kernel32.lib", um_library_path.size, um_library_path.data);
        add_specified_library(arena, kernel32_lib_path, null);
        
        int kernel32_load_error = os_load_file((char *)kernel32_lib_path.data, null, 0).file_does_not_exist;
        if(kernel32_load_error){
            // :Error mention Windows sdk.
            print("Error: Could not load '%.*s'.\n", kernel32_lib_path.size, kernel32_lib_path.data);
            print("       To compile without dynamically linking to kernel32.lib, use \n");
            print("       the command-line option '-nostdlib'.\n");
            return 1;
        }
    }
    
    struct string windows_kits_include_base = push_format_string(arena, "%.*s\\Include\\%llu.%llu.%llu.%llu", windows_kits_path.size, windows_kits_path.data, sdk_version[0], sdk_version[1], sdk_version[2], sdk_version[3]);
    
    // @note: For now always add the windows folders.
    add_system_include_directory(arena, windows_kits_include_base, string("/um"),     false);
    add_system_include_directory(arena, windows_kits_include_base, string("/shared"), false);
    add_system_include_directory(arena, windows_kits_include_base, string("/winrt"),  false);
    
    if(!no_standard_library) add_system_include_directory(arena, windows_kits_include_base, string("/ucrt"),   false);
    
#else // _WIN32
    
    string_list_add_uniquely(&globals.library_paths, arena, working_directory);
    string_list_add_uniquely(&globals.library_paths, arena, string("/usr/local/lib/x86_64-linux-gnu"));
    string_list_add_uniquely(&globals.library_paths, arena, string("/lib/x86_64-linux-gnu"));
    string_list_add_uniquely(&globals.library_paths, arena, string("/usr/lib/x86_64-linux-gnu"));
    string_list_add_uniquely(&globals.library_paths, arena, string("/usr/lib/x86_64-linux-gnu64"));
    string_list_add_uniquely(&globals.library_paths, arena, string("/usr/local/lib64"));
    string_list_add_uniquely(&globals.library_paths, arena, string("/lib64"));
    string_list_add_uniquely(&globals.library_paths, arena, string("/usr/lib64"));
    string_list_add_uniquely(&globals.library_paths, arena, string("/usr/local/lib"));
    string_list_add_uniquely(&globals.library_paths, arena, string("/lib"));
    string_list_add_uniquely(&globals.library_paths, arena, string("/usr/lib"));
    string_list_add_uniquely(&globals.library_paths, arena, string("/usr/x86_64-linux-gnu/lib64"));
    string_list_add_uniquely(&globals.library_paths, arena, string("/usr/x86_64-linux-gnu/lib"));
    
    // Process the -l options.
    for(struct string_list_node *library_node = globals.cli_options.l.list.first; library_node; library_node = library_node->next){
        add_specified_library(arena, string_concatenate(arena, string("lib"), library_node->string), null);
    }
    
    add_specified_library(arena, string("libc"), null);
    
    add_system_include_directory(arena, string("/usr/local/include"), string(""), false);
    add_system_include_directory(arena, string("/usr/include/x86_64-linux-gnu"), string(""), false);
    add_system_include_directory(arena, string("/usr/include"), string(""), false);
    
#endif // linux
    
    // 
    // Include ordering:
    //    
    //    Because there were some #include_next problems, our headers have to come first.
    //    Then the user-specified headers have to come, as we want the user to be able to overwrite 
    //    any of the system headers. For example, if we are compiling a different version of openssl,
    //    we don't want it to use the system openssl headers.
    //    So then there are the system includes and finally the -idirafter include.
    //    
    //    These directories however are sort of deduplicated in a weird way.
    //    First, the builtin are added (as above). Then the -isystem are added ahead of the system ones.
    //    Then the -idirafter are added, then the -I. The idirafter are appended while all the other ones
    //    are prepended.
    // 
    
    struct{
        struct string_list list;
        u32 prepend;
    } additional_include_directory_sources[] = {
        {globals.cli_options.isystem, 1},
        {globals.cli_options.idirafter, 0},
        {globals.cli_options.I, 1},
        {globals.cli_options.iquote, 1},
    };
    
    for(u32 source_index = 0; source_index < array_count(additional_include_directory_sources); source_index++){
        struct string_list list = additional_include_directory_sources[source_index].list;
        u32 prepend = additional_include_directory_sources[source_index].prepend;
        
        for(struct string_list_node *dir = prepend ? list.list.last : list.list.first; dir; dir = prepend ? dir->prev : dir->next){
            
            // 
            // Add all of the specified system include directories.
            // 
            
            struct string file_path = dir->string;
            canonicalize_slashes(file_path);
            if(path_is_relative(file_path)){
                file_path = concatenate_file_paths(arena, working_directory, file_path);
            }
            
            if(!path_is_directory((char *)file_path.data)){
                print("Error: Specified system include directory '%s' is not a directory.\n", file_path.data);
                return 1;
            }
            
            int found = 0;
            for(struct string_list_node *node = globals.system_include_directories.list.first; node; node = node->next){
                if(string_match(node->string, file_path)){
                    found = 1;
                    break;
                }
            }
            
            if(!found){
                if(prepend){
                    string_list_prefix(&globals.system_include_directories, arena, file_path);
                }else{
                    string_list_postfix(&globals.system_include_directories, arena, file_path);
                }
            }
        }
    }
    
    string_list_prefix(&globals.system_include_directories, arena, concatenate_file_paths(arena, strip_file_name(compiler_path), string("/implicit/include")));
    
    {  // :init_globals :globals init globals
        
        
#define make_const_typedef(postfix, TOKEN_kind, AST_kind, _string, _size, _align) \
globals.typedef_##postfix = (struct ast_type){                                    \
    .size   = _size,                                                              \
    .alignment = _align,                                                          \
    .kind   = AST_kind,                                                           \
}                                                                                 \

        make_const_typedef(void, TOKEN_void,     AST_void_type,    "void",               0, 1);
        
        make_const_typedef(Bool, TOKEN_Bool,     AST_integer_type, "_Bool",              1, 1);
        
        make_const_typedef(u8,   TOKEN_unsigned, AST_integer_type, "unsigned char",      1, 1);
        make_const_typedef(u16,  TOKEN_short,    AST_integer_type, "unsigned short",     2, 2);
        make_const_typedef(u32,  TOKEN_unsigned, AST_integer_type, "unsigned int",       4, 4);
        make_const_typedef(u64,  TOKEN_long,     AST_integer_type, "unsigned long long", 8, 8);
        make_const_typedef(u128, TOKEN_uint128,  AST_integer_type, "__uint128_t",      16, 16);
        
        make_const_typedef(s8,   TOKEN_char,     AST_integer_type, "char",       1, 1);
        make_const_typedef(s16,  TOKEN_short,    AST_integer_type, "short",      2, 2);
        make_const_typedef(s32,  TOKEN_int,      AST_integer_type, "int",        4, 4);
        make_const_typedef(s64,  TOKEN_long,     AST_integer_type, "long long",  8, 8);
        make_const_typedef(s128, TOKEN_int128,   AST_integer_type, "__int128_t", 16, 16);
        
        globals.typedef_s8.flags |= TYPE_FLAG_is_signed;
        globals.typedef_s16.flags |= TYPE_FLAG_is_signed;
        globals.typedef_s32.flags |= TYPE_FLAG_is_signed;
        globals.typedef_s64.flags |= TYPE_FLAG_is_signed;
        globals.typedef_s128.flags |= TYPE_FLAG_is_signed | TYPE_FLAG_is_extended_type;
        
        globals.typedef_u128.flags |= TYPE_FLAG_is_extended_type;
        
        make_const_typedef(atomic_bool, TOKEN_identifier, AST_atomic_integer_type, "atomic_bool",   1, 1);
        
        make_const_typedef(atomic_u8,   TOKEN_identifier, AST_atomic_integer_type, "atomic_uchar",  1, 1);
        make_const_typedef(atomic_u16,  TOKEN_identifier, AST_atomic_integer_type, "atomic_ushort", 2, 2);
        make_const_typedef(atomic_u32,  TOKEN_identifier, AST_atomic_integer_type, "atomic_uint",   4, 4);
        make_const_typedef(atomic_u64,  TOKEN_identifier, AST_atomic_integer_type, "atomic_ullong", 8, 8);
        
        make_const_typedef(atomic_s8,   TOKEN_identifier, AST_atomic_integer_type, "atomic_char",   1, 1);
        make_const_typedef(atomic_s16,  TOKEN_identifier, AST_atomic_integer_type, "atomic_short",  2, 2);
        make_const_typedef(atomic_s32,  TOKEN_identifier, AST_atomic_integer_type, "atomic_int",    4, 4);
        make_const_typedef(atomic_s64,  TOKEN_identifier, AST_atomic_integer_type, "atomic_llong",  8, 8);
        
        globals.typedef_atomic_bool.flags |= TYPE_FLAG_is_atomic;
        globals.typedef_atomic_u8.flags   |= TYPE_FLAG_is_atomic;
        globals.typedef_atomic_u16.flags  |= TYPE_FLAG_is_atomic;
        globals.typedef_atomic_u32.flags  |= TYPE_FLAG_is_atomic;
        globals.typedef_atomic_u64.flags  |= TYPE_FLAG_is_atomic;
        globals.typedef_atomic_u128.flags |= TYPE_FLAG_is_atomic | TYPE_FLAG_is_extended_type;
        globals.typedef_atomic_s8.flags   |= TYPE_FLAG_is_atomic | TYPE_FLAG_is_signed;
        globals.typedef_atomic_s16.flags  |= TYPE_FLAG_is_atomic | TYPE_FLAG_is_signed;
        globals.typedef_atomic_s32.flags  |= TYPE_FLAG_is_atomic | TYPE_FLAG_is_signed;
        globals.typedef_atomic_s64.flags  |= TYPE_FLAG_is_atomic | TYPE_FLAG_is_signed;
        globals.typedef_atomic_s128.flags |= TYPE_FLAG_is_atomic | TYPE_FLAG_is_signed | TYPE_FLAG_is_extended_type;
        
        make_const_typedef(f32,  TOKEN_float,    AST_float_type,   "float",              4, 4);
        make_const_typedef(f64,  TOKEN_double,   AST_float_type,   "double",             8, 8);
        make_const_typedef(f80,  TOKEN_double,   AST_float_type,   "long double",        16, 16);
        make_const_typedef(f128,  TOKEN_double,   AST_float_type,  "__float128",          16, 16);
        make_const_typedef(poison, TOKEN_void,   AST_void_type,    "poison",             8, 8);
        
        globals.typedef_f128.flags |= TYPE_FLAG_is_extended_type;
        
        // @note: only used during asm.
        globals.typedef_m128 = (struct ast_vector_type){.base = { .kind = AST_vector_type, .size = 16, .alignment = 16}, .base_type = &globals.typedef_s64};
        globals.typedef_m256 = (struct ast_vector_type){.base = { .kind = AST_vector_type, .size = 32, .alignment = 32}, .base_type = &globals.typedef_s64};
        
        globals.invalid_file.absolute_file_path = "*predefined token*";
        globals.invalid_file.file_index = -1;
        globals.file_table.invalid_file = &globals.invalid_file;
        {
            struct string_list predefines = {0};
            
            if(!globals.cli_options.no_predefines){
                struct string hardcoded_predefines = string_from_cstring(
                        "#define __HLC__ 1\n"            
                        
                        // @note: Don't define this as some Microsoft headers work differently if this is specified.
                        // "#define __STDC_VERSION__ 201112L\n"
                        // "#define __STDC__ 1\n" 
                        // 
                        "#define __STDC_NO_COMPLEX__ 1\n"
                        "#define __STDC_NO_THREADS__ 1\n"
                        "#define __STDC_NO_VLA__     1\n"
                        
                        );
                
                
                if(globals.output_file_type != OUTPUT_FILE_elf){
                    struct string windows_predefines = string_from_cstring(
                            "#define _WIN64 1\n"
                            "#define _WIN32 1\n"
                            "#define _M_X64 100\n"
                            "#define _M_AMD64 100\n"
                            "#define _MSC_EXTENSIONS 1\n"
                            "#define _INTEGRAL_MAX_BITS 64\n"
                            "#define _MSC_BUILD 0\n"
                            "#define _MSC_FULL_VER 192829336\n"
                            "#define _MSC_VER 1928\n"
                            
                            "#define __assume(a) (void)0\n"
                            );
                    string_list_postfix_no_copy(&predefines, arena, windows_predefines);
                }
                
                if(globals.output_file_type == OUTPUT_FILE_elf){
                    
                    if(globals.cli_options.fshort_wchar){
                        string_list_postfix_no_copy(&predefines, arena, string("#define __FSHORT_WCHAR__\n"));
                    }
                    
                    struct string linux_predefines = string_from_cstring(
                            
                            "#define __STDC__ 1\n"
                            
                            // Common Predefined Macros
                            
                            "#define __GNUC__ 11\n"
                            "#define __GNUC_MINOR__ 4\n"
                            "#define __GNUC_PATCHLEVEL__ 0\n"
                            "#define __GNUC_STDC_INLINE__ 1\n"
                            "#define __VERSION__ \"11.4.0\"\n"
                            
                            "#define __ELF__ 1\n"
                            "#define __USER_LABEL_PREFIX__\n"
                            
                            "#define __LP64__ 1\n"
                            "#define _LP64 1\n"
                            
                            // System-specific Predefines
                            
                            "#define unix 1\n"
                            "#define __unix 1\n"
                            "#define __unix__ 1\n"
                            
                            "#define linux 1\n"
                            "#define __linux 1\n"
                            "#define __linux__ 1\n"
                            
                            "#define __gnu_linux__ 1\n"
                            
                            "#define __amd64 1\n"
                            "#define __amd64__ 1\n"
                            "#define __x86_64 1\n"
                            "#define __x86_64__ 1\n"
                            
                            "#define __SSE__ 1\n"
                            "#define __SSE2__ 1\n"
                            
                            // hacks:
                            
                            "#define __extension__\n"
                            
                            "#define _Complex\n"
                            
                            "#define _Float32x float\n"
                            "#define _Float64x double\n"
                            "#define _Float32 float\n"
                            "#define _Float64 double\n"
                            
        #ifndef FUZZING
                            "#include <gcc_builtins.h>\n"
        #endif
                            );
                    string_list_postfix_no_copy(&predefines, arena, linux_predefines);
                }
                
                if(globals.cli_options.std){
                    static struct string version_strings[] = {
                        [STD_c89] = {0},
                        [STD_c90] = {0},
                        
                        [STD_c99] = const_string("#define __STDC_VERSION__ 199901L\n"),
                        [STD_c11] = const_string("#define __STDC_VERSION__ 201112L\n"),
                        [STD_c17] = const_string("#define __STDC_VERSION__ 201710L\n"),
                        [STD_c23] = const_string("#define __STDC_VERSION__ 202311L\n"),
                        [STD_clatest] = const_string("#define __STDC_VERSION__ 202311L\n"),
                        
                        [STD_gnu89] = {0},
                        [STD_gnu90] = {0},
                        [STD_gnu99] = const_string("#define __STDC_VERSION__ 199901L\n"),
                        [STD_gnu11] = const_string("#define __STDC_VERSION__ 201112L\n"),
                    };
                    
                    // string_list_postfix_no_copy(&predefines, arena, string("#define __STDC__ 1\n")); This is only included with /Zc:__STDC__ @cleanup:
                    
                    if(version_strings[globals.cli_options.std].data){
                        string_list_postfix_no_copy(&predefines, arena, version_strings[globals.cli_options.std]);
                    }
                }else if(globals.output_file_type == OUTPUT_FILE_elf){
                    string_list_postfix_no_copy(&predefines, arena, string("#define __STDC_VERSION__ 201112L\n"));
                }
                
                string_list_postfix_no_copy(&predefines, arena, hardcoded_predefines);
                
                // if(globals.cli_options.MD || globals.cli_options.MDd) string_list_postfix_no_copy(&predefines, arena, string("#define _DLL 1\n"));
                // if(globals.cli_options.MT || globals.cli_options.MTd || globals.cli_options.MD || globals.cli_options.MDd) string_list_postfix_no_copy(&predefines, arena, string("#define _MT 1\n"));
                // if(globals.cli_options.MTd || globals.cli_options.MDd) string_list_postfix_no_copy(&predefines, arena, string("#define _DEBUG 1\n"));
                
                const char months[12][4] = {"Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"};
                
#if _WIN32
                SYSTEMTIME LocalTime;
                GetLocalTime(&LocalTime);
                
                struct string date_define = push_format_string(arena, "#define __DATE__ \"%s %.2d %.4d\"\n", months[LocalTime.wMonth-1], LocalTime.wDay, LocalTime.wYear);
                
                string_list_postfix_no_copy(&predefines, arena, date_define);
                
                struct string time_define = push_format_string(arena, "#define __TIME__ \"%.2d:%.2d:%.2d\"\n", LocalTime.wHour, LocalTime.wMinute, LocalTime.wSecond); 
                string_list_postfix_no_copy(&predefines, arena, time_define);
#else
                time_t unix_time = time(NULL);
                struct tm *tm = localtime(&unix_time);
                
                struct string date_define = push_format_string(arena, "#define __DATE__ \"%s %.2d %.4d\"\n", months[tm->tm_mon-1], tm->tm_mday, tm->tm_year);
                
                string_list_postfix_no_copy(&predefines, arena, date_define);
                
                struct string time_define = push_format_string(arena, "#define __TIME__ \"%.2d:%.2d:%.2d\"\n", tm->tm_hour, tm->tm_min, tm->tm_sec); 
                string_list_postfix_no_copy(&predefines, arena, time_define);
#endif
                
                if(globals.compile_to_object){
                    string_list_postfix_no_copy(&predefines, arena, string("#define __HLC_COMPILE_TO_OBJECT__ 1\n"));
                }
            }
            
            // 
            // @note: Allow the user to overwrite predefines.
            // 
            for(struct string_list_node *predefine_node = globals.cli_options.D.list.first; predefine_node; predefine_node = predefine_node->next){
                struct string root_option = predefine_node->string;
                
                struct string define_to = root_option;
                struct string to_define = string_eat_until_characters_front(&define_to, " #=");
                
                if(to_define.size == 0){
                    print("Error: Expected an identifier to immediately follow '-D', e.g. '-Ddefine=1'. Got: -D%.*s\n", root_option.size, root_option.data);
                    return 1;
                }
                
                if(define_to.size){
                    string_eat_front(&define_to, 1); // Eat the delimiter.
                }else{
                    // "By default, the value associated with a symbol is 1."
                    define_to = string("1");
                }
                
                // We cannot simply patch up the value of the predefine node, as it would leave the total string size wrong.
                struct string define = push_format_string(arena, "#define %.*s %.*s\n", to_define.size, to_define.data, define_to.size, define_to.data);
                string_list_postfix_no_copy(&predefines, arena, define);
            }
            
            for(struct string_list_node *node = globals.cli_options.include.list.first; node; node = node->next){
                struct string path = node->string;
                if(!path_is_absolute(path)){
                    path = push_format_string(arena, "%.*s/%.*s", globals.working_directory.size, globals.working_directory.data, path.size, path.data);
                }
                struct string include = push_format_string(arena, "#include \"%.*s\"\n", path.size, path.data);
                string_list_postfix_no_copy(&predefines, arena, include);
            }
            
            struct string predefines_string = string_list_flatten(predefines, arena);
            globals.file_table.invalid_file->contents = predefines_string;
            globals.predefined_tokens = tokenize_raw(context, predefines_string);
        }
        
        globals.keyword_dllimport   = atom_for_string(string("dllimport"));
        globals.keyword_dllexport   = atom_for_string(string("dllexport"));
        globals.keyword_thread      = atom_for_string(string("thread"));
        globals.keyword_align       = atom_for_string(string("align"));
        globals.keyword_aligned     = atom_for_string(string("aligned"));
        globals.keyword_transparent_union = atom_for_string(string("transparent_union"));
        globals.keyword_noreturn    = atom_for_string(string("noreturn"));
        globals.keyword_Noreturn    = atom_for_string(string("_Noreturn"));
        globals.keyword_noinline    = atom_for_string(string("noinline"));
        globals.keyword_selectany   = atom_for_string(string("selectany"));
        globals.keyword_used        = atom_for_string(string("used"));
        globals.keyword_unused      = atom_for_string(string("unused"));
        globals.keyword_alias       = atom_for_string(string("alias"));
        globals.keyword_constructor = atom_for_string(string("constructor"));
        globals.keyword_cleanup     = atom_for_string(string("cleanup"));
        globals.keyword_fallthrough = atom_for_string(string("fallthrough"));
        globals.keyword_vector_size = atom_for_string(string("vector_size"));
        
        // hlc declspecs
        globals.keyword_inline_asm = atom_for_string(string("inline_asm"));
        globals.keyword_packed     = atom_for_string(string("packed"));
        globals.keyword_printlike  = atom_for_string(string("printlike"));
        
        
        // pragma directives
        globals.pragma_once    = atom_for_string(string("once"));
        globals.pragma_pack    = atom_for_string(string("pack"));
        globals.pragma_comment = atom_for_string(string("comment"));
        globals.pragma_compilation_unit = atom_for_string(string("compilation_unit"));
        
        globals.keyword__VA_ARGS__ = atom_for_string(string("__VA_ARGS__"));
        
        globals.invalid_identifier = atom_for_string(string("<invalid identifier>"));
        
        // :hlc_extension
        globals.keyword_data = atom_for_string(string("data"));
        globals.keyword_size = atom_for_string(string("size"));
        globals.keyword_main = atom_for_string(string("main"));
        
        for(enum memonic memonic = 0; memonic < MEMONIC_count; memonic += 1){
            if(asm_parse_table[memonic].memonic.data){
                add_memonic_to_string_to_memonic_table(asm_parse_table[memonic].memonic, memonic);
            }
        }
        
        for(enum memonic memonic = 1; memonic < MEMONIC_count; memonic += 1){
            //
            // Assert that the inline asm table is filled!
            //
            if(!asm_parse_table[memonic].memonic.data){
                print("Inline asm instruction %d not implemented.\n", memonic);
                os_debug_break();
            }
            
            u32 amount_of_operands = asm_parse_table[memonic].amount_of_operands;
            for(u32 operand_index = 0; operand_index < amount_of_operands; operand_index += 1){
                // Assert that at least _some_ operand flag is set.
                assert(asm_parse_table[memonic].operand_kind_flags[operand_index]);
            }
        }
        
        {
            //
            // set up inline assembly aliases:
            //
            add_memonic_to_string_to_memonic_table(string("rep"), MEMONIC_repe_prefix);
            
            add_memonic_to_string_to_memonic_table(string("cmovb"),   MEMONIC_cmovc);
            add_memonic_to_string_to_memonic_table(string("cmovnae"), MEMONIC_cmovc);
            add_memonic_to_string_to_memonic_table(string("cmovnb"),  MEMONIC_cmovnc);
            add_memonic_to_string_to_memonic_table(string("cmovae"),  MEMONIC_cmovnc);
            add_memonic_to_string_to_memonic_table(string("cmove"),   MEMONIC_cmovz);
            add_memonic_to_string_to_memonic_table(string("cmovne"),  MEMONIC_cmovnz);
            add_memonic_to_string_to_memonic_table(string("cmovna"),  MEMONIC_cmovbe);
            add_memonic_to_string_to_memonic_table(string("cmova"),   MEMONIC_cmovnbe);
            add_memonic_to_string_to_memonic_table(string("cmovpe"),  MEMONIC_cmovp);
            add_memonic_to_string_to_memonic_table(string("cmovpo"),  MEMONIC_cmovnp);
            add_memonic_to_string_to_memonic_table(string("cmovnge"), MEMONIC_cmovl);
            add_memonic_to_string_to_memonic_table(string("cmovge"),  MEMONIC_cmovnl);
            add_memonic_to_string_to_memonic_table(string("cmovng"),  MEMONIC_cmovle);
            add_memonic_to_string_to_memonic_table(string("cmovg"),   MEMONIC_cmovnle);
            
            add_memonic_to_string_to_memonic_table(string("setb"),   MEMONIC_setc);
            add_memonic_to_string_to_memonic_table(string("setnae"), MEMONIC_setc);
            add_memonic_to_string_to_memonic_table(string("setnb"),  MEMONIC_setnc);
            add_memonic_to_string_to_memonic_table(string("setae"),  MEMONIC_setnc);
            add_memonic_to_string_to_memonic_table(string("sete"),   MEMONIC_setz);
            add_memonic_to_string_to_memonic_table(string("setne"),  MEMONIC_setnz);
            add_memonic_to_string_to_memonic_table(string("setna"),  MEMONIC_setbe);
            add_memonic_to_string_to_memonic_table(string("seta"),   MEMONIC_setnbe);
            add_memonic_to_string_to_memonic_table(string("setpe"),  MEMONIC_setp);
            add_memonic_to_string_to_memonic_table(string("setpo"),  MEMONIC_setnp);
            add_memonic_to_string_to_memonic_table(string("setnge"), MEMONIC_setl);
            add_memonic_to_string_to_memonic_table(string("setge"),  MEMONIC_setnl);
            add_memonic_to_string_to_memonic_table(string("setng"),  MEMONIC_setle);
            add_memonic_to_string_to_memonic_table(string("setg"),   MEMONIC_setnle);
            
            add_memonic_to_string_to_memonic_table(string("jb"),   MEMONIC_jc);
            add_memonic_to_string_to_memonic_table(string("jnae"), MEMONIC_jc);
            add_memonic_to_string_to_memonic_table(string("jnb"),  MEMONIC_jnc);
            add_memonic_to_string_to_memonic_table(string("jae"),  MEMONIC_jnc);
            add_memonic_to_string_to_memonic_table(string("je"),   MEMONIC_jz);
            add_memonic_to_string_to_memonic_table(string("jne"),  MEMONIC_jnz);
            add_memonic_to_string_to_memonic_table(string("jna"),  MEMONIC_jbe);
            add_memonic_to_string_to_memonic_table(string("ja"),   MEMONIC_jnbe);
            add_memonic_to_string_to_memonic_table(string("jpe"),  MEMONIC_jp);
            add_memonic_to_string_to_memonic_table(string("jpo"),  MEMONIC_jnp);
            add_memonic_to_string_to_memonic_table(string("jnge"), MEMONIC_jl);
            add_memonic_to_string_to_memonic_table(string("jge"),  MEMONIC_jnl);
            add_memonic_to_string_to_memonic_table(string("jng"),  MEMONIC_jle);
            add_memonic_to_string_to_memonic_table(string("jg"),   MEMONIC_jnle);
            
            add_memonic_to_string_to_memonic_table(string("cmpgeps"),  MEMONIC_cmpnltps);
            add_memonic_to_string_to_memonic_table(string("cmpgtps"),  MEMONIC_cmpnleps);
            add_memonic_to_string_to_memonic_table(string("cmpngeps"), MEMONIC_cmpltps);
            add_memonic_to_string_to_memonic_table(string("cmpngtps"), MEMONIC_cmpleps);
            
            add_memonic_to_string_to_memonic_table(string("cmpgepd"),  MEMONIC_cmpnltpd);
            add_memonic_to_string_to_memonic_table(string("cmpgtpd"),  MEMONIC_cmpnlepd);
            add_memonic_to_string_to_memonic_table(string("cmpngepd"), MEMONIC_cmpltpd);
            add_memonic_to_string_to_memonic_table(string("cmpngtpd"), MEMONIC_cmplepd);
            
            add_memonic_to_string_to_memonic_table(string("cmpgesd"),  MEMONIC_cmpnltsd);
            add_memonic_to_string_to_memonic_table(string("cmpgtsd"),  MEMONIC_cmpnlesd);
            add_memonic_to_string_to_memonic_table(string("cmpngesd"), MEMONIC_cmpltsd);
            add_memonic_to_string_to_memonic_table(string("cmpngtsd"), MEMONIC_cmplesd);
            
            add_memonic_to_string_to_memonic_table(string("cmpgess"),  MEMONIC_cmpnltss);
            add_memonic_to_string_to_memonic_table(string("cmpgtss"),  MEMONIC_cmpnless);
            add_memonic_to_string_to_memonic_table(string("cmpngess"), MEMONIC_cmpltss);
            add_memonic_to_string_to_memonic_table(string("cmpngtss"), MEMONIC_cmpless);
            
        }
        
        begin_counter(context, create_perfect_keyword_tables);
        {
            // create the perfect hash table 'keyword'-> 'TOKEN_KIND'
            struct string keywords[array_count(keyword_table_entries)];
            
            for(u32 i = 0; i < array_count(keywords); i++){
                keywords[i] = keyword_table_entries[i].keyword;
            }
            
            for(u32 size = u32_round_up_to_next_power_of_two(array_count(keywords)); ; size <<= 1){
                struct temporary_memory temp = begin_temporary_memory(arena);
                
                struct keyword_table_entry *table = push_data(arena, struct keyword_table_entry, size);
                b32 should_continue = false;
                for(u32 i = 0; i < array_count(keywords); i++){
                    u32 hash = (u32)atom_hash(keywords[i]); // @cleanup: This technically goes out of bounds on a global. In the future this should be preprocessed anyway.
                    if(table[hash & (size - 1)].keyword.data){
                        end_temporary_memory(temp);
                        should_continue = true;
                        break;
                    }
                    table[hash & (size - 1)].keyword = (struct atom){ .data = keywords[i].data, .size = (u32)keywords[i].size, .string_hash = hash };
                    table[hash & (size - 1)].type   = keyword_table_entries[i].token_kind;
                }
                if(should_continue) continue;
                
                globals.keyword_table_size = size;
                globals.keyword_table = table;
                solidify_temporary_memory(temp);
                break;
            }
        }
        
        {
            // create the perfect hash table 'directive'-> 'TOKEN_KIND'
            struct string directives[array_count(directive_table_entries)];
            
            for(u32 i = 0; i < array_count(directives); i++){
                directives[i] = directive_table_entries[i].directive;
            }
            
            begin_counter(context, create_perfect_directive_table);
            for(u32 size = u32_round_up_to_next_power_of_two(array_count(directives)); ; size <<= 1){
                struct temporary_memory temp = begin_temporary_memory(arena);
                
                struct directive_table_entry *table = push_data(arena, struct directive_table_entry, size);
                b32 should_continue = false;
                for(u32 i = 0; i < array_count(directives); i++){
                    u32 hash = (u32)atom_hash(directives[i]); // @cleanup: This technically goes out of bounds on a global. In the future this should be preprocessed anyway.
                    if(table[hash & (size - 1)].directive.data){
                        end_temporary_memory(temp);
                        should_continue = true;
                        break;
                    }
                    table[hash & (size - 1)].directive = (struct atom){ .data = directives[i].data, .size = (u32)directives[i].size, .string_hash = hash };
                    table[hash & (size - 1)].type   = directive_table_entries[i].kind;
                }
                if(should_continue) continue;
                
                globals.directive_table_size = size;
                globals.directive_table = table;
                solidify_temporary_memory(temp);
                break;
            }
        }
        
        end_counter(context, create_perfect_keyword_tables);
        
        for(struct ast_type *basic_type = &globals.typedef_void; basic_type <= &globals.typedef_f128; basic_type++){
            
            struct ast_pointer_type *base = &globals.typedef_void_pointer;
            u64 index = basic_type - &globals.typedef_void;
            
            base[index].pointer_to = basic_type;
            base[index].base.kind = AST_pointer_type;
            base[index].base.size = 8;
            base[index].base.alignment = 8;
        }
        
        struct ast_function_type *seh_filter_function_type = parser_type_push(context, function_type);
        seh_filter_function_type->return_type = &globals.typedef_s32;
        seh_filter_function_type->flags |= FUNCTION_TYPE_FLAGS_is_seh_filter;
        globals.seh_filter_funtion_type = seh_filter_function_type;
        
        globals.wake_event = os_create_event();
        
        globals.declaration_sleeper_table = sleeper_table_create(1 << 8);
        globals.compound_sleeper_table = sleeper_table_create(1 << 8);
        
        // :ast_tables
        globals.global_declarations = ast_table_create(1 << 8);
        if(globals.compile_to_object) globals.external_declarations_at_function_scope = ast_table_create(1 << 8);
        globals.compound_types      = ast_table_create(1 << 8);
        
        globals.hacky_global_compilation_unit.index = -1;
        
        for(u32 index = 0; index < 2; index++){
            // 
            // The `_alloca` function needs to be intrinsic, as it needs to know a stack offset
            // that is only really known at compile time.
            // 
            
            static struct string alloca_name[] = {
                const_string("_alloca"),
                const_string("__builtin_alloca"),
            };
            
            struct token *alloca_token = push_dummy_token(arena, atom_for_string(alloca_name[index]), TOKEN_identifier);
            struct token *size_token = push_dummy_token(arena, atom_for_string(string("size")), TOKEN_identifier);
            
            struct ast_function_type *alloca_type = parser_type_push(context, function_type);
            alloca_type->return_type = &globals.typedef_void_pointer.base;
            
            struct ast_declaration *parameter_declaration = push_declaration(context, &globals.typedef_u64, null, size_token);
            parameter_declaration->compilation_unit = &globals.hacky_global_compilation_unit;
            ast_list_append(&alloca_type->argument_list, context->arena, &parameter_declaration->kind);
            
            register_intrinsic_function_declaration(context, alloca_token, alloca_type);
        }
        
        {
            struct token *va_start_token = push_dummy_token(arena, atom_for_string(string("__builtin_va_start")), TOKEN_identifier);
            struct token *va_list_token = push_dummy_token(arena, atom_for_string(string("va_list")), TOKEN_identifier);
            
            struct ast_function_type *va_start_type = parser_type_push(context, function_type);
            va_start_type->return_type = &globals.typedef_void;
            va_start_type->flags |= FUNCTION_TYPE_FLAGS_is_varargs;
            
            struct ast_declaration *parameter_declaration = push_declaration(context, &globals.typedef_void_pointer.base, null, va_list_token);
            parameter_declaration->compilation_unit = &globals.hacky_global_compilation_unit;
            ast_list_append(&va_start_type->argument_list, context->arena, &parameter_declaration->kind);
            
            register_intrinsic_function_declaration(context, va_start_token, va_start_type);
        }
        
        {
            struct token *va_arg_token = push_dummy_token(arena, atom_for_string(string("__builtin_va_arg")), TOKEN_identifier);
            struct token *va_list_token = push_dummy_token(arena, atom_for_string(string("va_list")), TOKEN_identifier);
            
            struct ast_function_type *va_arg_type = parser_type_push(context, function_type);
            va_arg_type->return_type = &globals.typedef_void_pointer.base;
            
            struct ast_declaration *parameter_declaration = push_declaration(context, &globals.typedef_void_pointer.base, null, va_list_token);
            parameter_declaration->compilation_unit = &globals.hacky_global_compilation_unit;
            ast_list_append(&va_arg_type->argument_list, context->arena, &parameter_declaration->kind);
            
            register_intrinsic_function_declaration(context, va_arg_token, va_arg_type);
        }
        
        {
            // 
            // The `__noop` function needs to be intrinsic, as it's arguments are not evaluated.
            // 
            struct token *noop_token = push_dummy_token(arena, atom_for_string(string("__noop")), TOKEN_identifier);
            
            struct ast_function_type *noop_type = parser_type_push(context, function_type);
            noop_type->return_type = &globals.typedef_s32;
            noop_type->flags |= FUNCTION_TYPE_FLAGS_is_varargs;
            
            register_intrinsic_function_declaration(context, noop_token, noop_type);
        }
        
        {
            // 
            // While the `__debugbreak` function does not _need_ to be intrinsic, we want it to be intrinsic so you do not have to include anything.
            // 
            struct token *debugbreak_token = push_dummy_token(arena, atom_for_string(string("__debugbreak")), TOKEN_identifier);
            
            struct ast_function_type *debugbreak_type = parser_type_push(context, function_type);
            debugbreak_type->return_type = &globals.typedef_void;
            
            register_intrinsic_function_declaration(context, debugbreak_token, debugbreak_type);
        }
        
        {   // 
            // void *_AddressOfReturnAddress(void)
            // 
            
            struct token *token = push_dummy_token(arena, atom_for_string(string("_AddressOfReturnAddress")), TOKEN_identifier);
            
            struct ast_function_type *type = parser_type_push(context, function_type);
            type->return_type = &globals.typedef_void_pointer.base;
            
            register_intrinsic_function_declaration(context, token, type);
        }
        
        {   // 
            // void *_ReturnAddress(void)
            // 
            
            struct token *token = push_dummy_token(arena, atom_for_string(string("_ReturnAddress")), TOKEN_identifier);
            
            struct ast_function_type *type = parser_type_push(context, function_type);
            type->return_type = &globals.typedef_void_pointer.base;
            
            register_intrinsic_function_declaration(context, token, type);
        }
        
        {   // 
            // void *_exception_info(void)
            // 
            
            struct token *token = push_dummy_token(arena, atom_for_string(string("_exception_info")), TOKEN_identifier);
            
            struct ast_function_type *type = parser_type_push(context, function_type);
            type->return_type = &globals.typedef_void_pointer.base;
            type->flags |= FUNCTION_TYPE_FLAGS_is_seh_intrinsic;
            
            register_intrinsic_function_declaration(context, token, type);
        }
        
        {   // 
            // unsigned __int32 _exception_code(void)
            // 
            
            struct token *token = push_dummy_token(arena, atom_for_string(string("_exception_code")), TOKEN_identifier);
            
            struct ast_function_type *type = parser_type_push(context, function_type);
            type->return_type = &globals.typedef_u32;
            type->flags |= FUNCTION_TYPE_FLAGS_is_seh_intrinsic;
            
            register_intrinsic_function_declaration(context, token, type);
        }
        
        {   // 
            // int _abnormal_termination(void)
            // 
            
            struct token *token = push_dummy_token(arena, atom_for_string(string("_abnormal_termination")), TOKEN_identifier);
            
            struct ast_function_type *type = parser_type_push(context, function_type);
            type->return_type = &globals.typedef_s32;
            type->flags |= FUNCTION_TYPE_FLAGS_is_seh_intrinsic;
            
            register_intrinsic_function_declaration(context, token, type);
        }
        
        {   // 
            // int __builtin_types_compatible_p(type, type)
            // 
            struct token *token = push_dummy_token(arena, atom_for_string(string("__builtin_types_compatible_p")), TOKEN_identifier);
            
            struct ast_function_type *type = parser_type_push(context, function_type);
            type->return_type = &globals.typedef_s32;
            type->flags |= FUNCTION_TYPE_FLAGS_needs_custom_argument_parsing;
            
            register_intrinsic_function_declaration(context, token, type);
        }
        
        {   // 
            // int __builtin_constant_p(type, type)
            // 
            struct token *token = push_dummy_token(arena, atom_for_string(string("__builtin_constant_p")), TOKEN_identifier);
            
            struct ast_function_type *type = parser_type_push(context, function_type);
            type->return_type = &globals.typedef_s32;
            type->flags |= FUNCTION_TYPE_FLAGS_needs_custom_argument_parsing;
            
            register_intrinsic_function_declaration(context, token, type);
        }
        
        {   // 
            // int __builtin_choose_expr(constant-expr, expr, expr)
            // 
            struct token *token = push_dummy_token(arena, atom_for_string(string("__builtin_choose_expr")), TOKEN_identifier);
            
            struct ast_function_type *type = parser_type_push(context, function_type);
            type->return_type = &globals.typedef_s32;
            type->flags |= FUNCTION_TYPE_FLAGS_needs_custom_argument_parsing;
            
            register_intrinsic_function_declaration(context, token, type);
        }
        
        
        globals.invalid_token.location_index = -1;
        globals.invalid_identifier_token = push_dummy_token(arena, globals.invalid_identifier, TOKEN_identifier);
        
        globals.poison_declaration = push_declaration(context, &globals.typedef_poison, null, globals.invalid_identifier_token);
        
        if(globals.output_file_type != OUTPUT_FILE_elf){
            // 
            // Special _Linker_ declarations. @cleanup _ImageBase.
            // 
            
            globals.tls_index_declaration = push_declaration(context, &globals.typedef_u32, null, push_dummy_token(arena, atom_for_string(string("_tls_index")), TOKEN_identifier));
            globals.tls_index_declaration->flags |= DECLARATION_FLAGS_is_global | DECLARATION_FLAGS_is_extern | DECLARATION_FLAGS_is_intrinsic;
            globals.tls_index_declaration->compilation_unit = &globals.hacky_global_compilation_unit;
            ast_table_add_or_return_previous_entry(&globals.global_declarations, &globals.tls_index_declaration->kind, globals.tls_index_declaration->identifier);
        }
        
        if(!globals.cli_options.warning_limit_specified) globals.cli_options.warning_limit = 100;
        if(!globals.cli_options.error_limit_specified)   globals.cli_options.error_limit = 100;
    }
    
    if(globals.cli_options.v){
        
        print("\n#include <...> search starts here:\n");
        for(struct string_list_node *node = globals.system_include_directories.list.first; node; node = node->next){
            print("    %.*s\n", node->string.amount, node->string.data);
        }
        print("\n");
    }
    
#if _WIN32
    {
        smm capacity = 0x8;
        smm count    = 0;
        
        struct system_include_file_entry *entries = push_data(arena, struct system_include_file_entry, capacity);
        
        for(struct string_list_node *node = globals.system_include_directories.list.first; node; node = node->next){
            
            struct file_path_entry{
                struct file_path_entry *next;
                struct string file_path;
            } initial_directory = {
                .file_path = node->string,
            };
            
            struct file_path_entry *directory_list = &initial_directory;
            
            while(directory_list){
                // 
                // Pop the path off of the 'directory_list'.
                // 
                struct string directory_path = directory_list->file_path;
                directory_list = directory_list->next;
                
                // 
                // Build the 'SearchBuffer' as "<directory_path>\*".
                // 
                char SearchBuffer[MAX_PATH];
                if(directory_path.size + 3 >= MAX_PATH){
                    // @cleanup:
                    print("WARNING: Directory path '%.*s' exceeds MAX_PATH. Ignoring it.\n", directory_path.size, directory_path.data);
                    continue;
                }
                
                memcpy(SearchBuffer, directory_path.data, directory_path.size);
                SearchBuffer[directory_path.size + 0] = '/';
                SearchBuffer[directory_path.size + 1] = '*';
                SearchBuffer[directory_path.size + 2] = 0;
                
                struct os_file_iterator file_iterator = os_file_iterator_initialize(SearchBuffer);
                
                if(!os_file_iterator_valid(&file_iterator)) continue; // I don't think this can happen.
                
                do{
                    struct string file_name = os_file_iterator_get(&file_iterator);
                    
                    if(os_file_iterator_is_directory(&file_iterator)){
                        if(string_match(file_name, string(".")) || string_match(file_name, string(".."))){
                            continue;
                        }
                        
                        // 
                        // If its a directory, allocate a new path and push it to the 'directory_list'.
                        // The new path is of the form <directory_path>\<FileName>
                        // 
                        
                        struct file_path_entry *new_directory_entry = push_struct(arena, struct file_path_entry);
                        new_directory_entry->file_path = push_format_string(arena, "%.*s/%.*s", directory_path.size, directory_path.data, file_name.size, file_name.data);
                        new_directory_entry->next = directory_list;
                        directory_list = new_directory_entry;
                        
                        continue;
                    }
                    
                    // 
                    // Check that the FileName ends in '.h'.
                    // 
                    // if((file_name_length < 2) || (FileName[file_name_length-1] != 'h') || (FileName[file_name_length-2] != '.')){ continue;}
                    
                    if(2 * count > capacity){
                        struct system_include_file_entry *new_entries = push_data(arena, struct system_include_file_entry, 2 * capacity);
                        
                        // Copy the hash table.
                        for(smm entry_index = 0; entry_index < capacity; entry_index++){
                            if(entries[entry_index].absolute_file_path == null) continue;
                            
                            smm hash = string_djb2_hash(entries[entry_index].include_string);
                            
                            for(smm table_index = 0; table_index < 2 * capacity; table_index++){
                                smm index = (hash + table_index) & (2 * capacity - 1);
                                
                                if(!new_entries[index].absolute_file_path){
                                    new_entries[index] = entries[entry_index];
                                    break;
                                }
                            }
                        }
                        
                        entries = new_entries;
                        capacity *= 2;
                    }
                    
                    struct string absolute_file_path = push_format_string(arena, "%.*s/%.*s", directory_path.size, directory_path.data, file_name.size, file_name.data);
                    struct string include_string     = create_string(absolute_file_path.data + (node->string.amount + 1), absolute_file_path.size - (node->string.amount + 1));
                    
#if _WIN32
                    hacky_canonicalize_file_for_case_insensitivity(&include_string);
#endif
                    
                    u64 hash = string_djb2_hash(include_string);
                    
                    for(smm table_index = 0; table_index < capacity; table_index++){
                        smm index = (hash + table_index) & (capacity - 1);
                        
                        if(!entries[index].absolute_file_path){
                            entries[index].include_string     = include_string;
                            entries[index].absolute_file_path = (char *)absolute_file_path.data;
                            
#if _WIN32
                            entries[index].file_size          = ((smm)file_iterator.find_data.nFileSizeHigh << 32) | file_iterator.find_data.nFileSizeLow;
#endif
                            count++;
                            break;
                        }
                        
                        // @note: Prefer earlier entries over later ones.
                        if(string_match(entries[index].include_string, include_string)) break;
                    }
                    
                } while(os_file_iterator_next(&file_iterator));
            }
        }
        
        globals.system_include_table.entries  = entries;
        globals.system_include_table.capacity = capacity;
        globals.system_include_table.count    = count;
    }
#endif
    
    struct string output_file_path = globals.cli_options.out;
    {
        // 
        // Build the output file path.
        // 
        // There are a couple of cases for how the output path is determined.
        // 
        //    1) The user does not specify the output path. 
        //       In this case the output path is:
        //           C:/the/working/directory/first_source_file
        //       The resulting files are:
        //           C:/the/working/directory/first_source_file.exe
        //           C:/the/working/directory/first_source_file.pdb
        //           
        //    2) The user specified a relative file path including a file name.
        //       In this case we prepend the working directory.
        //       The resulting files are:
        //           C:/the/working/directory/user/specified.exe
        //           C:/the/working/directory/user/specified.pdb
        //       
        //    3) The user specified a relative file path ending in a directory.
        //       In this case we append the first source file again.
        //       
        //    4) Option 2) and 3) have an analogous version for full paths.
        // 
        
        if(path_is_relative(output_file_path)){
            output_file_path = concatenate_file_paths(arena, working_directory, output_file_path);
        }
        
        if(path_is_directory((char *)output_file_path.data)){
            struct string file_name = strip_file_extension(strip_file_path(((struct work_tokenize_file *)files_to_parse.first->data)->absolute_file_path));
            if(string_match(file_name, string("-"))) file_name = string("a");
            
            output_file_path = concatenate_file_paths(arena, output_file_path, file_name);
        }
    }
    
    smm thread_count = 1;
    if(globals.cli_options.thread_count_specified && globals.cli_options.MP){
        print("Error: Found both a /MP and a /thread_count %llu option.\n", globals.cli_options.thread_count);
        return 1;
    }
    
    int number_of_processors = os_get_number_of_processors();
    
    if(globals.cli_options.thread_count_specified){
        thread_count = globals.cli_options.thread_count;
        if(thread_count > 10 * number_of_processors){
            print("Error: /thread_count option specifies a thread count of more than 10 times the number of processors on the system.\n");
            return 1;
        }
    }
    
    if(globals.cli_options.MP){
        // For not limit the amount of threads to the amount of compilation units.
        // This is maybe wrong, but right now it prevents some race conditions when compiling with CMAKE that require big refactors to fix.
        thread_count = (files_to_parse.amount < number_of_processors) ? files_to_parse.amount : number_of_processors;
    }
    
#if _WIN32
    if(globals.cli_options.EP || globals.cli_options.P || globals.cli_options.E){
        
        globals.skip_line_directives = globals.cli_options.EP;
        
        if(globals.cli_options.P){
            struct string output_file_name = globals.cli_options.Fi;
            
            if(!output_file_name.data){
                struct string root = strip_file_extension(output_file_path);
                output_file_name = push_format_string(arena, "%.*s.i", root.size, root.data);
            }
            
            globals.preprocessed_file_handle = os_open_file((char *)output_file_name.data, OS_OPEN_write);
        }else{
            globals.preprocessed_file_handle = stdout;
        }
        thread_count = 1;
    }
#else
    if(globals.cli_options.EP || globals.cli_options.E){
        globals.skip_line_directives = globals.cli_options.EP || globals.cli_options.P;
        
        if(globals.cli_options.out.data){
            struct string output_file_name = globals.cli_options.out;
            globals.preprocessed_file_handle = os_open_file((char *)output_file_name.data, OS_OPEN_write);
        }else{
            globals.preprocessed_file_handle = stdout;
        }
        thread_count = 1;
    }
#endif
    
    if(globals.cli_options.fPIC && !(globals.output_file_type == OUTPUT_FILE_elf && globals.compile_to_object) && !globals.preprocessed_file_handle){
        print("Error: The '-fPIC' option is only supported when compiling ELF object files.\n");
        return 1;
    }
    
    if(globals.output_file_type == OUTPUT_FILE_elf && globals.compile_to_object){
        if(!globals.cli_options.fno_PIE){
            globals.cli_options.fPIE = 1;
        }
    }else{
        globals.cli_options.fPIE = 0; // @cleanup: I think pie is what we are currently doing.
        globals.cli_options.fPIC = 0; // @cleanup: I think pie is what we are currently doing.
    }
    
    
    // @note: thread '0' is the main thread
    struct thread_info *thread_infos = push_data(arena, struct thread_info, thread_count);
    globals.thread_infos = thread_infos;
    globals.thread_count = thread_count;
    
    thread_infos[0].context = context;
    
    for(u32 thread_index = 1; thread_index < thread_count; thread_index++){
        struct thread_info *thread_info = thread_infos + thread_index;
        thread_info->thread_index = thread_index;
    }
    
    init_context(context, thread_infos + 0, arena);
    
    stage_one_tokenize_and_preprocess_time = os_get_time_in_seconds();
    
    // 
    // get it going:
    // 
    
    struct compilation_unit *compilation_units = push_data(arena, struct compilation_unit, files_to_parse.amount);
    globals.compilation_units.first = compilation_units;
    globals.compilation_units.last  = compilation_units + files_to_parse.amount - 1;
    globals.first_compilation_unit = globals.compilation_units.first;
    {
        smm index = 0;
        for(struct work_queue_entry *entry = files_to_parse.first; entry; entry = entry->next){
            
            struct compilation_unit *unit = compilation_units + index;
            unit->index = index++;
            unit->static_declaration_table = ast_table_create(128);
            unit->static_sleeper_table     = sleeper_table_create(1 << 8);
            unit->is_token_static_table.capacity = 0x100;
            unit->is_token_static_table.size = 0;
            unit->is_token_static_table.data = push_data(context->arena, struct is_token_static, 0x100);
            if(entry->next) unit->next = unit + 1;
            
            struct work_tokenize_file *work = entry->data;
            work->compilation_unit = unit;
        }
        
        assert(index == files_to_parse.amount);
    }
    
    end_counter(context, startup);
    
    //
    // COMPILE_STAGE_tokenize_files
    //
    
    // We _just_ pushed all the files into the work 'globals.work_queue_tokenize_files' and started the threads. 
    // Each file is a compilation unit. These 'compilation_units' first get tokenized and preprocessed,
    // then "chopped into pieces", such that we can parse each global scope entry individually.
    // Finally, these global scope entries get appended to the `work_queue_parse_global_scope_entries`.
    
    globals.compile_stage = COMPILE_STAGE_tokenize_files; // Needs to happen before we bring the threads online.
    
    work_queue_append_list(&globals.work_queue_tokenize_files, files_to_parse.first, files_to_parse.last, files_to_parse.amount);
    
    // @note: thread '0' is the main thread, so just start all other ones
    for(u32 thread_index = 1; thread_index < thread_count; thread_index++){
        os_create_thread(work_thread_proc, &thread_infos[thread_index]);
    }
    
    while(globals.work_queue_tokenize_files.work_entries_in_flight > 0) worker_work(context, &globals.work_queue_tokenize_files, worker_preprocess_file);
    
    // Ensure that all thread wrote in `thread_infos[thread_index].context`.
    for(u32 thread_index = 1; thread_index < thread_count; thread_index++){
        while(atomic_load(struct context *, thread_infos[thread_index].context) == null){
            _mm_pause();
        };
    }
    
    assert(globals.work_queue_tokenize_files.work_entries_in_flight == 0);
    if(globals.an_error_has_occurred) goto end;
    
    // 
    // If no errors occurred, we want to report all warnings.
    // 
    print_warning_or_error_reports(context);
    
    stage_one_tokenize_and_preprocess_time = os_get_time_in_seconds() - stage_one_tokenize_and_preprocess_time;
    
    
    // We have printed the preprocessed files in `worker_preprocess_file`
    if(globals.preprocessed_file_handle){
        // 
        // Add pragmas that were specified.
        //   1) #pragma comment(linker, "/ALTERNATENAME:strdup=_strdup")
        //   2) #pragma comment(lib, "dbghelp")
        
        char buffer[0x100];
        for(struct alternate_name *name = globals.alternate_names.first; name; name = name->next){
            int length = snprintf(buffer, sizeof(buffer), "#pragma comment(linker, \"/ALTERNATENAME:%.*s=%.*s\")\n", (int)name->source.size, name->source.data, (int)name->destination.size, name->destination.data);
            os_file_write(globals.preprocessed_file_handle, buffer, (u32)length);
        }
        
        for(struct specified_library *library = globals.specified_libraries.first; library; library = library->next){
            int length = snprintf(buffer, sizeof(buffer), "#pragma comment(lib, \"%.*s\")\n", (int)library->library_path.size, library->library_path.data);
            os_file_write(globals.preprocessed_file_handle, buffer, (u32)length);
        }
        
        return 0;
    }
    
    if(globals.cli_options.write_dependencies || globals.cli_options.dependencies || globals.cli_options.MMD || globals.cli_options.MM){
        b32 wants_print = globals.cli_options.dependencies || globals.cli_options.MM;
        b32 wants_write = globals.cli_options.write_dependencies || globals.cli_options.MMD;
        
        struct string dependency_file = globals.cli_options.MF;
        b32 print_dependencies = wants_print && !dependency_file.data;
        
        if(!dependency_file.data && wants_write){
            struct string root = strip_file_extension(output_file_path);
            dependency_file = push_format_string(arena, "%.*s.d", root.size, root.data);
        }
        
        u8 *dependency_file_start = arena_current(&context->scratch);
        
        b32 has_target = false;
        
        for(struct string_list_node *node = globals.cli_options.MT.list.first; node; node = node->next){
            if(has_target) push_string_copy(&context->scratch, string(" "));
            push_string_copy(&context->scratch, node->string);
            has_target = true;
        }
        
        for(struct string_list_node *node = globals.cli_options.MQ.list.first; node; node = node->next){
            if(has_target) push_string_copy(&context->scratch, string(" "));
            struct string quoted_target = makefile_quote(arena, node->string);
            push_string_copy(&context->scratch, quoted_target);
            has_target = true;
        }
        
        if(!has_target){
            struct string default_target = strip_file_path(output_file_path);
            if(globals.cli_options.out.data && !path_is_directory((char *)globals.cli_options.out.data)){
                default_target = globals.cli_options.out;
            }
            struct string target = makefile_quote(arena, default_target);
            push_string_copy(&context->scratch, target);
        }
        
        push_string_copy(&context->scratch, string(":"));
        
        int skip_system_dependencies = globals.cli_options.MM || globals.cli_options.MMD;
        
        for(smm file_index = 0; file_index < array_count(globals.file_table.data); file_index++){
            struct file *it = globals.file_table.data[file_index];
            if(!it) continue;
            if(skip_system_dependencies && it->is_system_include) continue;
            
            push_string_copy(&context->scratch, string(" \\\n    "));
            struct string dependency = makefile_quote(arena, string_from_cstring(it->absolute_file_path));
            push_string_copy(&context->scratch, dependency);
        }
        
        push_string_copy(&context->scratch, string("\n"));
        
        u8 *dependency_file_end = arena_current(&context->scratch);
        
        if(print_dependencies || string_match(dependency_file, string("-"))){
            os_print_string((char *)dependency_file_start, dependency_file_end - dependency_file_start);
        }else{
            assert(dependency_file.data);
            int success = os_write_file((char *)dependency_file.data, dependency_file_start, dependency_file_end - dependency_file_start);
            if(!success){
                print("Warning: Failed to write dependency file '%.*s'.\n", dependency_file.size, dependency_file.data);
            }
        }
        
        if(wants_print) return 0;
    }
    
    
#if 0
    for(smm compilation_unit_index = 0; compilation_unit_index < globals.compilation_units.amount; compilation_unit_index++){
        struct compilation_unit *compilation_unit = &globals.compilation_units.data[compilation_unit_index];
        
        print("%s:\n", compilation_unit->main_file->absolute_file_path);
        for(u32 entry_index = 0; entry_index < compilation_unit->is_token_static_table.capacity; entry_index++){
            struct token *token = compilation_unit->is_token_static_table.data[entry_index].token;
            if(token){
                if(compilation_unit->is_token_static_table.data[entry_index].is_static){
                    print("    static ");
                }else{
                    print("    extern ");
                }
                print_token(context, token, /*print_whitespace_and_comments*/0);
                print("\n");
            }
        }
        print("\n");
    }
#endif
    
    // 
    // COMPILE_STAGE_parse_global_scope_entries
    // 
    
    // If the global scope entry is a function definition the body gets put into the work queue for the next stage.
    // If we encounter an identifier we do not know about yet, we add this global scope entry into the 'sleeper_table'
    // where it waits for the identifier to resolve.
    // In the end of this phase all types and global declarations are known.
    
    globals.compile_stage = COMPILE_STAGE_parse_global_scope_entries;
    
    stage_two_parsing_time = os_get_time_in_seconds();
    
    while(globals.work_queue_parse_global_scope_entries.work_entries_in_flight > 0) worker_work(context, &globals.work_queue_parse_global_scope_entries, worker_parse_global_scope_entry);
    
    assert(globals.work_queue_parse_global_scope_entries.work_entries_in_flight == 0);
    if(globals.an_error_has_occurred) goto end;
    
    // If /Zs was specified, we have succeeded when we get here!
    if(globals.cli_options.syntax_check) return 0;
    
    struct string_list attempted_entry_point_string_list = {};
    
    if(!globals.cli_options.no_entry){
        
        // 
        // Try to determine the entry point, output file name and subsystem, 
        // from the functions that exist in the executable.
        // 
        static struct{
            enum output_file_type file_type;
            enum subsystem subsystem;
            struct string entry_point_name;
            char *pre_main_file;
            char *pre_main_file_no_args;
            char *pre_main_file_envp;
        } table[] = {
            // Table is in order of preference.
            
            { OUTPUT_FILE_exe, SUBSYSTEM_console, const_string("_start")},
            { OUTPUT_FILE_exe, SUBSYSTEM_console, const_string("main"),     "implicit/Windows/pre_main.c",    "implicit/Windows/pre_main_no_args.c",  "implicit/Windows/pre_main_envp.c"},
            { OUTPUT_FILE_exe, SUBSYSTEM_console, const_string("wmain"),    "implicit/Windows/pre_wmain.c",   "implicit/Windows/pre_wmain_no_args.c", "implicit/Windows/pre_wmain_envp.c"},
            { OUTPUT_FILE_exe, SUBSYSTEM_windows, const_string("WinMain"),  "implicit/Windows/pre_WinMain.c"  },  // These always need to have args I am pretty sure.
            { OUTPUT_FILE_exe, SUBSYSTEM_windows, const_string("wWinMain"), "implicit/Windows/pre_wWinMain.c" }, // These always need to have args I am pretty sure.
            
            { OUTPUT_FILE_dll, SUBSYSTEM_windows, const_string("DllMain") },
            
            { OUTPUT_FILE_efi, SUBSYSTEM_efi_application, const_string("_start") },
            { OUTPUT_FILE_efi, SUBSYSTEM_efi_application, const_string("efi_main") },
            { OUTPUT_FILE_efi, SUBSYSTEM_efi_application, const_string("EfiMain") },
            
            { OUTPUT_FILE_elf, SUBSYSTEM_console, const_string("_start")},
            { OUTPUT_FILE_elf, SUBSYSTEM_console, const_string("main"), "implicit/Linux/pre_main.c",    "implicit/Linux/pre_main_no_args.c",  "implicit/Linux/pre_main_envp.c"},
        };
        
        for(u32 index = 0; index < array_count(table); index++){
            // Only check entry points, we are allowed to.
            if(globals.output_file_type != OUTPUT_FILE_unset && table[index].file_type != globals.output_file_type) continue;
            if(globals.subsystem != 0 && table[index].subsystem != globals.subsystem) continue;
            if(globals.cli_options.entry.data && !string_match(table[index].entry_point_name, globals.cli_options.entry)) continue;
            
            struct atom atom = atom_for_string(table[index].entry_point_name);
            
            if(attempted_entry_point_string_list.amount_of_strings){
                string_list_postfix(&attempted_entry_point_string_list, arena, string(", "));
            }
            string_list_postfix(&attempted_entry_point_string_list, arena, atom_get_string(atom));
            
            
            if(!globals.cli_options.entry.data){
                struct ast_declaration *declaration = (struct ast_declaration *)ast_table_get(&globals.global_declarations, atom);
                if(!declaration || !declaration->assign_expr || declaration->type->kind != AST_function_type) continue;
                
                if(table[index].pre_main_file){
                    smm argument_count = ((struct ast_function_type *)declaration->type)->argument_list.count;
                    
                    char *pre_main_file = null;
                    switch(argument_count){
                        case 0: pre_main_file = table[index].pre_main_file_no_args; break;
                        case 2: pre_main_file = table[index].pre_main_file; break;
                        case 3: pre_main_file = table[index].pre_main_file_envp; break;
                        case 4: pre_main_file = table[index].pre_main_file; break;
                    }
                    
                    if(!pre_main_file){
                        // The final reported error will be a better error reporting than anything we could produce here.
                        pre_main_file = table[index].pre_main_file;
                    }
                    
                    // 
                    // We need to load the pre-main file.
                    // 
                    struct string premain_path = concatenate_file_paths(arena, strip_file_name(compiler_path), string_from_cstring(pre_main_file));
                    
                    struct os_file file = os_load_file((char *)premain_path.data, 0, 0);
                    if(file.file_does_not_exist){
                        print("Error: Implicit premain compilation unit was not found.\n");
                        print("       If this is intended you can use the '-no_premain'\n");
                        print("       command line option to squelch this warning.\n");
                        print("       This file is usually contained in: \n");
                        print("             \"<compiler-path>/%s\".", pre_main_file);
                        print("       @incomplete: The -no_premain option currently does not exist :)\n");
                        return 1;
                    }
                    
                    // 
                    // Allocate a new compilation unit.
                    // 
                    struct compilation_unit *compilation_unit = push_struct(arena, struct compilation_unit);
                    compilation_unit->index = globals.compilation_units.last->index + 1; // @cleanup: are we sure 'compilation_unit->last' exists?
                    compilation_unit->static_declaration_table = ast_table_create(32);
                    compilation_unit->static_sleeper_table = sleeper_table_create(32);
                    compilation_unit->is_token_static_table.capacity = 32;
                    compilation_unit->is_token_static_table.size = 0;
                    compilation_unit->is_token_static_table.data = push_data(arena, struct is_token_static, 32);
                    
                    globals.compilation_units.last->next = compilation_unit;
                    globals.compilation_units.last = compilation_unit;
                    
                    // 
                    // This feels somewhat dumb.
                    // 
                    struct work_tokenize_file *work = push_struct(arena, struct work_tokenize_file);
                    work->absolute_file_path = premain_path;
                    work->file_size = file.size;
                    work->compilation_unit = compilation_unit;
                    
                    struct work_queue_entry *work_entry = push_struct(arena, struct work_queue_entry);
                    work_entry->data  = work;
                    
                    globals.compile_stage = COMPILE_STAGE_tokenize_files; // Reset the compile stage before tokenizing, otherwise error tokens won't be copied.
                    
                    worker_preprocess_file(context, work_entry); // This preprocesses the file and then adds things into the work_queue below.
                    
                    globals.compile_stage = COMPILE_STAGE_parse_global_scope_entries; // We are back!
                    
                    // Parse the new file.
                    while(globals.work_queue_parse_global_scope_entries.work_entries_in_flight > 0) worker_work(context, &globals.work_queue_parse_global_scope_entries, worker_parse_global_scope_entry);
                    
                    atom = atom_for_string(string("_start"));
                }
            }
            
            globals.output_file_type = table[index].file_type;
            globals.subsystem        = table[index].subsystem;
            globals.entry_point_name = atom;
            break;
        }
        
        if(!globals.entry_point_name.data){
            if(globals.cli_options.entry.data){
                // The entry point was not a canonical one, but it was specified on the command line.
                globals.entry_point_name = atom_for_string(globals.cli_options.entry);
            }else if(globals.output_file_type == OUTPUT_FILE_dll){
                // For dlls it should be legal to not have an entry point.
                globals.cli_options.no_entry = 1;
            }else{
                // :DelayCouldNotFindEntryPoint
                // 
                // We cannot immediately report an error here, as we want to report undeclared identifiers and such.
                // We are only supposed to print this error after we made sure there are no other errors at global scope.
            }
        }
        
#if _WIN32
        // Default to .exe
        if(globals.output_file_type == OUTPUT_FILE_unset) globals.output_file_type = OUTPUT_FILE_exe;
#else
        if(globals.output_file_type == OUTPUT_FILE_unset) globals.output_file_type = OUTPUT_FILE_elf;
#endif
    }
    
    // Infer the subsystem by the output file type.
    if(globals.subsystem == 0){
        switch(globals.output_file_type){
            case OUTPUT_FILE_obj: break;
            case OUTPUT_FILE_exe: globals.subsystem = SUBSYSTEM_console; break;
            case OUTPUT_FILE_dll: globals.subsystem = SUBSYSTEM_windows; break;
            case OUTPUT_FILE_efi: globals.subsystem = SUBSYSTEM_efi_application; break;
            
            // @hmm:
            case OUTPUT_FILE_elf: globals.subsystem = SUBSYSTEM_console; break;
            default: invalid_code_path;
        }
    }
    
    //
    // At this point no more sleepers will get filled in.
    // So _if_ there are any, report them.
    // The later parse stage (COMPILE_STAGE_parse_function) should error directly if something is 
    // undeclared, as all global symbols are known.
    //
    begin_counter(context, unresolved_sleepers);
    
    report_errors_for_unresolved_sleepers(context);
    if(globals.an_error_has_occurred) goto end;
    
    end_counter(context, unresolved_sleepers);
    
    //
    // COMPILE_STAGE_parse_function
    //
    
    // At this point we know about all global declarations and global types. Pick up a function and parse its body.
    // Here we can report errors _on the spot_ and do not have to sleep on undeclared identifiers.
    // We do not queue the functions to emit code in the next stage, as we want to eliminate dead functions.
    // MSVC makes this actually necessary, as a dead function might call a dll-import which is not linked against.
    
    globals.compile_stage = COMPILE_STAGE_parse_function;
    
#if _WIN32
    SetEvent(globals.wake_event);
    ResetEvent(globals.wake_event);
#endif
    
    while(globals.work_queue_parse_functions.work_entries_in_flight > 0){
        worker_work(context, &globals.work_queue_parse_functions, worker_parse_function);
        assert(!context->should_sleep);
    }
    
    assert(globals.work_queue_parse_functions.work_entries_in_flight == 0);
    if(globals.an_error_has_occurred) goto end;
    
    
    // @cleanup: is there a good way here to assert that nothing is sleeping?
    
    
    if(globals.seh_used){
        
        struct atom atom = atom_for_string(string("__C_specific_handler"));
        
        struct ast_declaration *decl = (struct ast_declaration *)ast_table_get(&globals.global_declarations, atom);
        
        if(decl && decl->assign_expr){
            // We found a user-defined version, add a global reference to it!
            add_global_reference_for_declaration(arena, decl);
        }else{
            
            if(decl){
                // It is not defined, but we already have it.
            }else{
                struct token *token = push_dummy_token(arena, atom, TOKEN_identifier);
                
                struct ast_function_type *type = parser_type_push(context, function_type);
                type->return_type = &globals.typedef_s32;
                
                decl = register_intrinsic_function_declaration(context, token, type);
                decl->flags &= ~DECLARATION_FLAGS_is_intrinsic;
            }
            
            decl->flags |= DECLARATION_FLAGS_is_dllimport;
            decl->flags |= DECLARATION_FLAGS_need_dllimport_stub_function;
            decl->flags |= DECLARATION_FLAGS_is_reachable_from_entry;
            
            struct import_library_node *ntdll = null;
            
            for(struct import_library_node *dll = globals.import_libraries.first; dll; dll = dll->next){
                if(string_match_case_insensitive(dll->name, string("ntdll.dll"))){
                    ntdll = dll;
                    break;
                }
            }
            
            if(!ntdll){
                ntdll = push_struct(arena, struct import_library_node);
                ntdll->name = string("ntdll.dll");
                sll_push_back(globals.import_libraries, ntdll);
                globals.import_libraries.amount += 1;
            }
            
            struct import_node *import_node = push_struct(arena, struct import_node);
            import_node->import_name = atom_get_string(atom);
            sll_push_back(ntdll->import_list, import_node);
            ntdll->import_list.count += 1;
            
            if(decl->kind == AST_function){
                ((struct ast_function *)decl)->import_node = import_node;
            }
        }
        
        if(decl->kind != AST_function){
            // :Error
            report_error(context, decl->identifier, "__C_specific_handler defined as non-function. It is needed for Structured Exception Handling (SEH) (__try/__except).");
        }else{
            globals.C_specific_handler_declaration = (struct ast_function *)decl;
        } 
    }
    
    
    stage_two_parsing_time = os_get_time_in_seconds() - stage_two_parsing_time;
    
    //
    // COMPILE_STAGE_emit_code
    //
    
    // We first have to figure out which functions are used. We do that by analyzing the call graph, 
    // which we have build while parsing. We walk this graph and queue all functions that are referenced
    // into the 'work_queue_stage_three'.
    // We then emit all of the code for these functions. At any point we could encounter a global identifier
    // which we have not yet emitted. In this case we emit a 'patch' which then gets filled in during  'write_coff'.
    
    stage_three_emit_code_time = os_get_time_in_seconds();
    
    // At this point all parsing is complete and there should not really be any errors anymore.
    
    globals.compile_stage = COMPILE_STAGE_emit_code;
    
    if(!globals.compile_to_object){
        // If we are not compiling to an object file, we should now be loading / parsing all of the libraries.
        // In theory, we _could_ parse them lazily.
        
        for(struct specified_library *node = globals.specified_libraries.first; node; node = node->next){
            // @note: We always add the 'specified_libraries' as unique strings.
            //        In theory, there could be two paths to the same library, but whatever.
            struct string library = node->library_path;
            struct string full_library_path = zero_struct;
            
            if(path_is_absolute(library)){
                full_library_path = push_zero_terminated_string_copy(context->arena, library);
            }else{
                for(struct string_list_node *library_path_node = globals.library_paths.list.first; library_path_node; library_path_node = library_path_node->next){
                    struct string file_path = concatenate_file_paths(context->arena, library_path_node->string, library);
                    
                    if(!get_file_extension(file_path).size){
#if _WIN32
                        static struct string library_file_extensions[] = {const_string(".lib")};
#else
                        static struct string library_file_extensions[] = {const_string(".so"), const_string(".a")};
#endif
                        
                        for(u32 file_extension_index = 0; file_extension_index < array_count(library_file_extensions); file_extension_index++){
                            struct string test_file_path = string_concatenate(context->arena, file_path, library_file_extensions[file_extension_index]);
                            
                            struct os_file file = os_load_file((char *)test_file_path.data, 0, 0);
                            
                            if(!file.file_does_not_exist){
                                full_library_path = test_file_path;
                                break;
                            }
                        }
                        
                        if(full_library_path.data) break;
                    }else{
                        struct os_file file = os_load_file((char *)file_path.data, 0, 0);
                        
                        if(!file.file_does_not_exist){
                            full_library_path = file_path;
                            break;
                        }
                    }
                }
                
                if(!full_library_path.data){
                    begin_error_report(context);
                    report_error(context, node->pragma_compilation_unit_token, "Error: Could not find specified library '%.*s'.\n", library.size, library.data);
                    
                    report_error(context, null, "Library paths:");
                    for(struct string_list_node *library_path_node = globals.library_paths.list.first; library_path_node; library_path_node = library_path_node->next){
                        report_error(context, null, "    %.*s", library_path_node->string.size, library_path_node->string.data);
                    }
                    report_error(context, null, "");
                    report_error(context, null, "You can add your own library search paths using /LIBPATH option.");
                    end_error_report(context);
                    globals.an_error_has_occurred = true;
                    continue;
                }
            }
            
            struct string_list library_list = {0};
            string_list_postfix_no_copy(&library_list, arena, full_library_path);
            
            struct string linker_script_file_name = {0}; // We are just going to assume for now (for the error message) that linker script do not refer to other linker scripts.
            
            for(struct string_list_node *string_list_node = library_list.list.first; string_list_node; string_list_node = string_list_node->next){
                full_library_path = string_list_node->string;
                
                struct os_file file = load_file_into_arena((char *)full_library_path.data, arena);
                
                if(file.file_does_not_exist){
                    if(linker_script_file_name.data){
                        report_error(context, null, "Error: Library '%.*s' specified in linker script '%.*s' does not exist.", full_library_path.size, full_library_path.data, linker_script_file_name.size, linker_script_file_name.data);
                    }else{
                        report_error(context, null, "Error: Library '%.*s' does not exist.", full_library_path.size, full_library_path.data);
                    }
                    globals.an_error_has_occurred = true;
                    continue;
                }
                
                if(file.size >= 8 && memcmp(file.data, "!<arch>\n", 8) == 0){
                    int parse_error = ar_parse_file(file, full_library_path, context->arena);
                    if(parse_error){
                        report_error(context, null, "Error: Failed to parse library '%.*s'.", full_library_path.size, full_library_path.data);
                        globals.an_error_has_occurred = true;
                    }
                }else if(file.size >= 4 && memcmp(file.data, "\x7f" "ELF", 4) == 0){
                    int parse_error = elf_parse_file(file, full_library_path, context->arena);
                    if(parse_error){
                        report_error(context, null, "Error: Failed to parse shared object file '%.*s'.", full_library_path.size, full_library_path.data);
                        globals.an_error_has_occurred = true;
                    }
                }else if(data_is_utf8(file.data, file.size)){
                    
                    linker_script_file_name = full_library_path;
                    
                    struct string linker_script = create_string(file.data, file.size);
                    
                    struct string *tokens = push_data(arena, struct string, 0);
                    
                    while(linker_script.size){
                        eat_whitespaces_and_newlines(&linker_script);
                        
                        if(!linker_script.size) break;
                        
                        u8 *start = linker_script.data;
                        
                        if(string_front_match(linker_script, "/*")){
                            while(linker_script.size){
                                eat_until_char(&linker_script, '*', true);
                                if(linker_script.size && linker_script.data[0] == '/'){
                                    string_eat_front(&linker_script, 1);
                                    break;
                                }
                            }
                            continue;
                        }
                        
                        if(linker_script.data[0] == '#'){
                            eat_until_char(&linker_script, '\n', true);
                            continue;
                        }
                        
                        if(linker_script.data[0] == '"'){
                            string_eat_front(&linker_script, 1);
                            eat_until_char(&linker_script, '"', true);
                        }else{
                            struct string directive_or_file_path = string_eat_characters_front(&linker_script, "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_.$/\\~=+[]*?-!^:");
                            if(!directive_or_file_path.size){
                                // Open parens and stuff.
                                string_eat_front(&linker_script, 1);
                            }
                        }
                        
                        u8 *end = linker_script.data;
                        assert(start != end);
                        
                        struct string *out = push_struct(arena, struct string);
                        out->data = start;
                        out->size = end - start;
                    }
                    
                    u64 amount_of_tokens = push_data(arena, struct string, 0) - tokens;
                    
#define get_token() (token_index < amount_of_tokens) ? tokens[token_index++] : string("")
                    
                    for(u64 token_index = 0; token_index < amount_of_tokens;){
                        
                        struct string directive = get_token();
                        if(!string_match(get_token(), string("("))){
                            report_error(context, null, "Failed to parse linker script '%.*s'. Expected '(' after directive '%.*s' at top level.", full_library_path.size, full_library_path.data, directive.size, directive.data);
                            break;
                        }
                        
                        if(string_match(directive, string("OUTPUT_FORMAT"))){
                            for(struct string format = get_token(); token_index < amount_of_tokens; format = get_token()){
                                if(string_match(format, string(")"))) break;
                                
                                // @cleanup: Check the format?
                            }
                        }else if(string_match(directive, string("GROUP"))){
                            for(struct string path_or_as_needed = get_token(); token_index < amount_of_tokens; path_or_as_needed = get_token()){
                                if(string_match(path_or_as_needed, string(")"))) break;
                                
                                if(string_match(path_or_as_needed, string("AS_NEEDED"))){
                                    
                                    if(!string_match(get_token(), string("("))){
                                        report_error(context, null, "Failed to parse linker script '%.*s'. Expected '(' after directive '%.*s' inside '%.*s'.", full_library_path.size, full_library_path.data, path_or_as_needed.size, path_or_as_needed.data, directive.size, directive.data);
                                        break;
                                    }
                                    
                                    for(struct string path = get_token(); token_index < amount_of_tokens; path = get_token()){
                                        if(string_match(path, string(")"))) break;
                                        
                                        path = push_zero_terminated_string_copy(arena, path);
                                        string_list_postfix_no_copy(&library_list, arena, path);
                                    }
                                }else{
                                    path_or_as_needed = push_zero_terminated_string_copy(arena, path_or_as_needed);
                                    string_list_postfix_no_copy(&library_list, arena, path_or_as_needed);
                                }
                            }
                        }else{
                            print("Warning: Unhandled linker script directive '%.*s' in script '%.*s'\n", directive.size, directive.data, full_library_path.size, full_library_path.data);
                            
                            for(struct string format = get_token(); token_index < amount_of_tokens; format = get_token()){
                                if(string_match(format, string(")"))) break;
                            }
                        }
                        
                        if(!string_match(tokens[token_index-1], string(")"))){
                            report_error(context, null, "Failed to parse linker script '%.*s'. Expected ')' ending directive '%.*s' at top level.", full_library_path.size, full_library_path.data, directive.size, directive.data);
                        }
                    }
#undef get_token
                }else{
                    print("Linking to unknown file %.*s\n", full_library_path.size, full_library_path.data);
                }
            }
            
        }
        
        if(globals.an_error_has_occurred) goto end;
    }
    
    // compute reachability information    :only_emit_functions_that_are_reachable_from_main
    // 
    // Do a depth first search on the call graph to compute
    // what is reachable from 'entry_point'.        
    // 
    
    if(!globals.cli_options.no_entry){
        
        struct atom entry_point = globals.entry_point_name;
        
        if(!entry_point.data){
            // :DelayCouldNotFindEntryPoint
            // 
            // We have waited until here to report errors, because we wanted to possibly report undeclared identifiers 
            // which were responsible for no entry point.
            
            
            char *file_type;
            switch(globals.output_file_type){
                case OUTPUT_FILE_unset: file_type = "unspecified file type"; break;
                case OUTPUT_FILE_exe: file_type = "file type '.exe'"; break;
                case OUTPUT_FILE_dll: file_type = "file type '.dll'"; break;
                case OUTPUT_FILE_efi: file_type = "file type '.efi'"; break;
                case OUTPUT_FILE_elf: file_type = "file type elf"; break;
                default: file_type = "???"; break;
            }
            
            char *subsystem;
            switch((int)globals.subsystem){
                case 0: subsystem = "unspecified 'subsystem'"; break;
                case SUBSYSTEM_console: subsystem = "subsystem 'console'"; break;
                case SUBSYSTEM_windows: subsystem = "subsystem 'windows'"; break;
                case SUBSYSTEM_efi_application: subsystem = "subsystem 'efi application'"; break;
                default: subsystem = (char *)push_format_string(arena, "subystem %d", globals.subsystem).data; break;
            }
            
            begin_error_report(context);
            report_error(context, null, "Error: Could not find a canonical \"main\" function for %s and %s.", file_type, subsystem);
            
            if(attempted_entry_point_string_list.amount_of_strings == 0){
                report_error(context, null, "       Because of the combination of file types and subsystem we did not search for a canonical entry point.");
            }else{
                struct string attempted = string_list_flatten(attempted_entry_point_string_list, arena);
                report_error(context, null, "       Attempted to find the following: %.*s.", attempted.size, attempted.data);
            }
            
            struct string compiler_directory = strip_file_name(compiler_path);
            report_error(context, null, "       You can either add a pre-main file from the '%.*simplicit' directory as a compilation unit,", compiler_directory.size, compiler_directory.data);
            report_error(context, null, "       or you can specify an entry point for your program using the '-entry:<name>' command line option.");
            
            end_error_report(context);
            globals.an_error_has_occurred = 1;
            
            goto end;
        }
        
        globals.entry_point = get_entry_point_or_error(context);
        if(globals.an_error_has_occurred) goto end;
        
        // @note: do this manually instead of calling 'add_potential_entry_point' as we are in a later 
        //        compilation stage, and do not have to do it atomically.
        struct declaration_reference_node *entry_point_node = push_struct(arena, struct declaration_reference_node);
        entry_point_node->declaration = &globals.entry_point->as_decl;
        entry_point_node->token       = globals.entry_point->identifier;
        entry_point_node->next = globals.globally_referenced_declarations;
        globals.globally_referenced_declarations = entry_point_node;
    }
    
    if(globals.compile_to_object){
        // 
        // For an .obj any external function is a potential entry point.
        // 
        
        for(u32 table_index = 0; table_index < globals.global_declarations.capacity; table_index++){
            enum ast_kind *ast = globals.global_declarations.nodes[table_index].ast;
            if(!ast) continue;
            
            if(*ast == IR_function){    
                struct ast_function *function = (struct ast_function *)ast;
                assert(!(function->as_decl.flags & DECLARATION_FLAGS_is_static)); // These are 'global_declarations' they should not be static.
                
                // If the function is not defined, thats fine in an obj.
                // Don't add a function_node as otherwise it would get marked as referenced 
                // and hence we would emit a unresolved external, but we only want to do that,
                // if it is actually used which we do in the depth first search below.
                if(!function->scope && !(function->as_decl.flags & DECLARATION_FLAGS_is_alias)) continue;
                
                assert(!(function->as_decl.flags & DECLARATION_FLAGS_is_intrinsic)); // Intrinsic functions should not have a scope.
                
                if(function->type->flags & FUNCTION_TYPE_FLAGS_is_inline_asm) continue;
                
                struct declaration_reference_node *function_node = push_struct(arena, struct declaration_reference_node);
                function_node->declaration = &function->as_decl;
                function_node->next = globals.globally_referenced_declarations;
                
                globals.globally_referenced_declarations = function_node;
            }else if(*ast == IR_declaration){
                struct ast_declaration *decl = (struct ast_declaration *)ast;
                assert(!(decl->flags & DECLARATION_FLAGS_is_static)); // These are 'global_declarations' they should not be static.
                if(decl->flags & DECLARATION_FLAGS_is_enum_member) continue; // Don't add enum members.
                
                // Don't add reference nodes for explicitly external declarations.
                if((decl->flags & (DECLARATION_FLAGS_is_extern | DECLARATION_FLAGS_is_dllimport)) && !(decl->flags & DECLARATION_FLAGS_is_alias) && !decl->assign_expr) continue;
                
                struct declaration_reference_node *declaration_node = push_struct(arena, struct declaration_reference_node);
                declaration_node->declaration = decl;
                declaration_node->next = globals.globally_referenced_declarations;
                
                globals.globally_referenced_declarations = declaration_node;
            }
        }
    }
    
    struct temporary_memory temp = begin_temporary_memory(&context->scratch);
    
    begin_error_report(context);
    
    for(struct declaration_reference_node *entry = globals.globally_referenced_declarations; entry; entry = entry->next){
        
        struct ast_declaration *initial_declaration = entry->declaration;
        
        // 
        // @cleanup: This seems bad, we have to do here essentially the same stuff for
        //           root-level declarations, as we have to for all other declarations.
        //           So we should find a way to handle the 'initial_declaration' in the same way 
        //           as all the referenced declarations.
        // 
        
        if(initial_declaration->flags & DECLARATION_FLAGS_is_reachable_from_entry) continue;
        initial_declaration->flags |= DECLARATION_FLAGS_is_reachable_from_entry;
        
        if((initial_declaration->kind == IR_function) && initial_declaration->assign_expr){
            // Queue the entry point, if it is a defined function.
            work_queue_push_work(context, &globals.work_queue_emit_code, initial_declaration);
        }
        
        if((initial_declaration->kind == IR_declaration) && initial_declaration->assign_expr){
            // @cleanup: This should probably not happen on the main thread.
            //           Furthermore, we also want to report errors for initializers that are non-constant but not referenced.
            initial_declaration->memory_location = evaluate_static_initializer(context, initial_declaration);
        }
        
        if(initial_declaration->flags & DECLARATION_FLAGS_is_alias){
            int success = resolve_used_alias_declaration(context, initial_declaration);
            if(!success) break;
        }
        
        // If this declaration does not reference any other declarations we are done.
        if(!initial_declaration->referenced_declarations.first) continue;
        
        struct{
            struct reachability_stack_node{
                struct reachability_stack_node *next;
                struct ast_declaration *declaration;
                struct declaration_reference_node *at;
            } *first, *last;
        } stack = zero_struct;
        
        // Push the initial_declaration as the root of our search onto the stack.
        struct reachability_stack_node initial_node = zero_struct;
        initial_node.declaration = initial_declaration;
        initial_node.at = initial_declaration->referenced_declarations.first;
        
        sll_push_front(stack, &initial_node);
        
        while(!sll_is_empty(stack)){
            struct reachability_stack_node *node = stack.first;
            
            if(!node->at){
                // recurse up
                sll_pop_front(stack);
            }else{
                // recurse down into 'node->at'
                struct ast_declaration *declaration = node->at->declaration;
                
                if(!(declaration->flags & DECLARATION_FLAGS_is_reachable_from_entry)){
                    declaration->flags |= DECLARATION_FLAGS_is_reachable_from_entry;
                    
                    if(declaration->flags & DECLARATION_FLAGS_is_alias){
                        int success = resolve_used_alias_declaration(context, declaration);
                        if(!success) break;
                    }else if(declaration->kind == IR_function){
                        // 
                        // If the declaration is a defined function, queue it up.
                        // It might not be defined, as it might be a dllimport with missing `__declspec(dllimport)`.
                        // 
                        struct ast_function *function = (struct ast_function *)declaration;
                        
                        if(function->as_decl.flags & DECLARATION_FLAGS_is_intrinsic){
                            // 
                            // Don't do anything for intrinsic functions.
                            // 
                        }else if(!function->scope){
                            
                            if(!globals.compile_to_object){
                                
                                if(function->as_decl.flags & DECLARATION_FLAGS_is_dllexport){
                                    report_error(context, function->identifier, "A referenced function marked '__declspec(dllexport)' must be defined."); // :Error
                                    report_error(context, node->at->token, "... Here the function was referenced.");
                                }else{
                                    lookup_declaration_in_libraries(context, &function->as_decl, node->at->token);
                                }
                            }
                        }else if(!(function->type->flags & FUNCTION_TYPE_FLAGS_is_inline_asm)){
                            work_queue_push_work(context, &globals.work_queue_emit_code, function);
                        }
                    }else{
                        
                        // @cleanup: Maybe this should also be done and reported for unreachable declarations.
                        if(type_is_array_of_unknown_size(declaration->type)){
                            // 
                            // From the c-spec:
                            // 
                            // "If at the end of the translation unit containing
                            // 
                            //     int i[];
                            // 
                            // the array i still has incomplete type, the implicit initializer causes it to have one element,
                            // which is set to zero on program startup."
                            // 
                            
                            report_warning(context, WARNING_array_of_unknown_size_never_filled_in, declaration->identifier, "Bounds for array of unknown size were never filled in. Assuming an array length of one.");
                            patch_array_size(context, (struct ast_array_type *)declaration->type, 1, declaration->identifier);
                        }
                        
                        if(declaration->assign_expr){
                            // @cleanup: This should probably not happen on the main thread.
                            //           Furthermore, we also want to report errors for initializers that are non-constant but not referenced.
                            declaration->memory_location = evaluate_static_initializer(context, declaration);
                        }
                        
                        if(!globals.compile_to_object){
                            
                            if(!declaration->assign_expr && (declaration->flags & (DECLARATION_FLAGS_is_extern | DECLARATION_FLAGS_is_dllimport))){
                                
                                lookup_declaration_in_libraries(context, declaration, node->at->token);
                            }
                        }
                    }
                    
                    if(declaration->referenced_declarations.first){
                        // note: we only want to recurse once into any given function.
                        struct reachability_stack_node *new_node = push_struct(&context->scratch, struct reachability_stack_node);
                        new_node->declaration = declaration;
                        new_node->at = declaration->referenced_declarations.first;
                        
                        sll_push_front(stack, new_node);
                    }
                }
                
                node->at = node->at->next;
            }
        }
    }
    
    end_temporary_memory(temp);
    
    // #pragma comment(linker, "/ALTERNATENAME:strdup=_strdup").
    for(struct alternate_name *alternate_name = globals.alternate_names.first; alternate_name; alternate_name = alternate_name->next){
        struct ast_declaration *source      = (struct ast_declaration *)ast_table_get(&globals.global_declarations, alternate_name->source);
        struct ast_declaration *destination = (struct ast_declaration *)ast_table_get(&globals.global_declarations, alternate_name->destination);
        
        if(warning_enabled[WARNING_ALTERNATENAME_type_mismatch] && source && destination){
            if(!types_are_equal(source->type, destination->type)){
                struct string source_type      = push_type_string(context->arena, &context->scratch, source->type);
                struct string destination_type = push_type_string(context->arena, &context->scratch, destination->type);
                
                begin_error_report(context);
                report_warning(context, WARNING_ALTERNATENAME_type_mismatch, alternate_name->token, "/ALTERNATENAME source (%.*s) and destination (%.*s) have mismatching type.", alternate_name->source.size, alternate_name->source.data, alternate_name->destination.size, alternate_name->destination.data);
                report_warning(context, WARNING_ALTERNATENAME_type_mismatch, source->identifier, "Source has type '%.*s'.", source_type.size, source_type.data);
                report_warning(context, WARNING_ALTERNATENAME_type_mismatch, destination->identifier, "Destination has type '%.*s'.", destination_type.size, destination_type.data);
                end_error_report(context);
            }
        }
        
        if(source && (source->flags & DECLARATION_FLAGS_is_reachable_from_entry) && destination && destination->assign_expr){
            begin_error_report(context);
            report_error(context, alternate_name->token, "/ALTERNATENAME currently does not support linking to defined identifiers.");
            report_error(context, get_initializer_token(destination), "Here, the destination '%.*s' was defined.", alternate_name->destination.size, alternate_name->destination.data);
            end_error_report(context);
            continue;
        }
    }
    
    end_error_report(context);
    
    if(context->error){
        globals.an_error_has_occurred = 1;
        goto end;
    }
    
    while(globals.work_queue_emit_code.work_entries_in_flight > 0) worker_work(context, &globals.work_queue_emit_code, worker_emit_code);
    assert(globals.work_queue_emit_code.work_entries_in_flight == 0);
    if(globals.an_error_has_occurred) goto end;
    
    
    // 
    // Evaluate the initializers for all unnamed global declarations (struct/array literals).
    // @cleanup: This could be threaded, is this really where we want to do this?
    // 
    
    for(smm thread_index = 0; thread_index < globals.thread_count; thread_index++){
        struct context *thread_context = globals.thread_infos[thread_index].context;
        
        for_ast_list(thread_context->global_struct_and_array_literals){
            struct ast_declaration *decl = (struct ast_declaration *)it->value;
            decl->memory_location = evaluate_static_initializer(thread_context, decl);
        }
        
        if(thread_context->error){
            globals.an_error_has_occurred = true;
        }
    }
    
    
    
    stage_three_emit_code_time = os_get_time_in_seconds() - stage_three_emit_code_time;
    
    //
    // stage four is not really a thing, we just report linker type errors 
    // 
    // @cleanup: does this have to happen after 'emit_code', it feels like it does not and it would be better 
    //           to do it earlier, in the case where emitting code takes a while. (E.g. when we get to optimization).
    // 
    
    if(!globals.compile_to_object){
        
        if(warning_enabled[WARNING_function_defined_but_unreachable] || warning_enabled[WARNING_function_declared_but_never_defined]){
            
            for(struct compilation_unit *compilation_unit = &globals.hacky_global_compilation_unit; compilation_unit; compilation_unit = compilation_unit->next){
                struct ast_table *table = &compilation_unit->static_declaration_table;
                
                for(u64 table_index = 0; table_index < table->capacity; table_index++){
                    enum ast_kind *ast = table->nodes[table_index].ast;
                    if(!ast) continue;
                    
                    if(*ast == AST_function){
                        struct ast_function *function = (struct ast_function *)ast;
                        
                        if(!(function->as_decl.flags & (DECLARATION_FLAGS_is_reachable_from_entry | DECLARATION_FLAGS_is_intrinsic | DECLARATION_FLAGS_is_selectany)) && !(function->type->flags & FUNCTION_TYPE_FLAGS_is_inline_asm)){
                            if(function->scope){
                                report_warning(context, WARNING_function_defined_but_unreachable, function->identifier, "Function was defined but unreachable.");
                            }else{
                                report_warning(context, WARNING_function_declared_but_never_defined, function->identifier, "Function was declared but never defined.");
                            }
                        }
                    }else{
                        // Declaration or typedef.
#if 0
                        if(!(decl->flags & (DECLARATION_FLAGS_is_extern | DECLARATION_FLAGS_is_dllimport))){
                            report_warning(context, WARNING_unreachable_declaration, decl->base.token, "Discarding unreachable, global declaration.");
                        }
#endif
                    }
                }
            }
        }
    }
    
    end:; 
    
    if(globals.wake_event){
        os_destroy_event(globals.wake_event);
        globals.wake_event = 0;
    }
    
    print_warning_or_error_reports(context);
    
    stage_four_linking = os_get_time_in_seconds();
    
    if(!globals.an_error_has_occurred){
        
        // 
        // At this point no error occurred, and we are all ready 
        // to actually assemble the output files.
        // 
        
        if(!get_file_extension(output_file_path).size){
            struct string file_extension = zero_struct;
            switch(globals.output_file_type){
                case OUTPUT_FILE_exe: file_extension = string(".exe"); break;
                case OUTPUT_FILE_dll: file_extension = string(".dll"); break;
                case OUTPUT_FILE_obj: file_extension = string(".obj"); break;
                case OUTPUT_FILE_efi: file_extension = string(".efi"); break;
                case OUTPUT_FILE_elf: file_extension = globals.cli_options.obj ? string(".o") : string(""); break;
                invalid_default_case();
            }
            output_file_path = string_concatenate(arena, output_file_path, file_extension);
        }
        
        // The emit arena is fixed size 4 gigs, so we can print an error, if we exceed it.
        struct memory_arena emit_arena = create_memory_arena(giga_bytes(4), 2.0f, mega_bytes(10));
        emit_arena.out_of_memory_string = "Error: Maximum executable file size exceeded. Cannot emit a valid executable file.\n"; // :Error
        
        if(globals.output_file_type == OUTPUT_FILE_obj){
            write_obj(output_file_path, &emit_arena, arena); 
        }else if(globals.output_file_type == OUTPUT_FILE_elf){
            if(globals.cli_options.obj){
                write_elf_object(output_file_path, &emit_arena, arena, &context->scratch);
            }else{
                write_elf(output_file_path, &emit_arena, arena, &context->scratch);
            }
        }else{
            write_coff(output_file_path, &emit_arena, arena); 
        }
    }
    
    stage_four_linking = os_get_time_in_seconds() - stage_four_linking;
    
    // signal all the threads to sleep, this right now is only here to time the threads
    globals.threads_should_exit = true;
    #if _WIN32
    SetEvent(globals.wake_event);
    #endif
    
    smm amount_of_lines_preprocessed = 0;
    smm amount_of_lines = 0;
    smm amount_of_bytes = 0;
    for(smm file_index = 0; file_index < array_count(globals.file_table.data); file_index++){
        struct file *it = globals.file_table.data[file_index];
        if(!it) continue;
        
        amount_of_lines += it->lines;
        amount_of_lines_preprocessed += it->lines * it->amount_of_times_included;
        amount_of_bytes += it->contents.size;
    }
    
    if(globals.an_error_has_occurred){
        print("\nErrors detected, compilation stopped.\n");
        return 1;
    }
    
    f64 end_time = os_get_time_in_seconds();
    f64 time_in_seconds = (end_time - begin_time);
    
    if(!globals.cli_options.quiet) print("\nTotal Lines: %lld | Total Lines Preprocessed %lld | Total Bytes %$$lldB | Time: %.3fs\n", amount_of_lines, amount_of_lines_preprocessed, amount_of_bytes, time_in_seconds);
    
    f64 overhead = time_in_seconds - (stage_one_tokenize_and_preprocess_time + stage_two_parsing_time + stage_three_emit_code_time + stage_four_linking);
    if(!globals.cli_options.quiet) print("preprocessing %.3fs (%.3f%%) | compiling %.3fs (%.3f%%) | code gen %.3fs (%.3f%%) | linking %.3fs (%.3f%%) | overhead %.3fs (%.3f%%)\n", 
            stage_one_tokenize_and_preprocess_time,  100.0 * stage_one_tokenize_and_preprocess_time/time_in_seconds,
            stage_two_parsing_time,                  100.0 * stage_two_parsing_time/time_in_seconds,
            stage_three_emit_code_time,              100.0 * stage_three_emit_code_time/time_in_seconds,
            stage_four_linking,                      100.0 * stage_four_linking/time_in_seconds,
            overhead,                                100.0 * overhead/time_in_seconds);
    
#if !time_perfomance
    (void)begin_cycle_time;
#else
    end_counter(context, total);
    u64 time_in_cycles = __rdtsc() - begin_cycle_time;
    
    // :timing :performance :counters
    
    for(u32 i = 0; i < thread_count; i++){
        struct timing_context timing_context = zero_struct;
        print("Thread %d:\n", i);
        collate_timing_info(&timing_context, thread_infos[i].context->timing_events);
        
        if(i == 0){
            collate_timing_info(&timing_context, print_coff_timing_wrapper.timing_events);
        }
        
        report_timing(&timing_context, time_in_cycles, time_in_seconds);
    }
    
    // dump_timing_data(&timing_context, "timing.dump");
#endif
}



