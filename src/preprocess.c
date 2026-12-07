
//////////////////////////////////////////////////////////////////////////
//                               Tokenizer                              //
//////////////////////////////////////////////////////////////////////////

// The main entry point is 'file_tokenize_and_preprocess'.
// The tokenizer loads a file and spits out a 'token_bucket_array', which
// then is traversed using the 'next_token', 'prev_token', 'get_current_token'
// etc. api.
// Whenever the tokenizer loads a file it first calls 'tokenize_file_raw'.
// This gives back a 'token_bucket_array' which has not been preprocessed
// and no keywords have been resolved.
// Then 'file_tokenize_and_preprocess' loops over all tokens using
// 'maybe_expand_current_token_and_eat' which handles defines.
// This is some of the most scary code in the entire code base, because the
// C-preprocessor is really hacky.                              11.09.2020


struct define_argument{
    struct define_argument *next;
    struct atom argument;
    smm argument_index;
    
    // We only expand arguments that we have to:
    // "A parameter in the replacement list, unless preceded by a # or ## 
    // preprocessing token or followed by a ## preprocessing token, is replaced
    // by the corresponding argument after all macros is contained therein
    // have been expanded."                                 31.01.2021
    smm needs_to_be_expanded_count;
    
    // We store whether we have to stringify this argument, so that we know whether we can skip
    // whitespace and comment tokens while collecting arguments for the define.
    // @cleanup: We could think about using this to only ever expand the argument once.
    smm stringify_index;
};

struct define_argument_list{
    struct define_argument *first;
    struct define_argument *last;
    smm count;
};

func struct define_argument *lookup_define_argument(struct define_argument_list list, struct token *ident){
    struct define_argument *ret = null;
    for(struct define_argument *arg_it = list.first; arg_it; arg_it = arg_it->next){
        if(atoms_match(arg_it->argument, ident->atom)){
            ret = arg_it;
            break;
        }
    }
    return ret;
}

struct define_replacement_node{
    struct define_replacement_node *next;
    enum define_replacement_kind{
        DEFINE_REPLACEMENT_tokens,   // just append the 'tokens' in the replacement node
        DEFINE_REPLACEMENT_argument, // append the expanded argument in 'argument_index'
        DEFINE_REPLACEMENT_hash,     // stringify argument 'stringify_argument' and append it
        DEFINE_REPLACEMENT_hashhash, // concatenate prefix_argument and postfix_argument
    } kind;
    
    union{
        struct token_array tokens; // DEFINE_REPLACEMENT_tokens
        smm stringify_index;    // DEFINE_REPLACEMENT_hash
        
        struct{
            smm argument_index;        
            struct define_argument *argument;
            smm needs_to_be_expanded_counter;
        }; // DEFINE_REPLACEMENT_argument,
        
        struct{
            // :cannot_store_prefix
            smm prefix_argument;         // can be '-1' if invalid
            smm postfix_argument;        // can be '-1' if invalid
            struct token *postfix_token; // used if 'postfix_argument == -1'
        }; // DEFINE_REPLACEMENT_hashhash
    };
};

enum builtin_define_type{
    BUILTIN_DEFINE_none,
    BUILTIN_DEFINE_defined,
    BUILTIN_DEFINE___FILE__,
    BUILTIN_DEFINE___LINE__,
    BUILTIN_DEFINE___COUNTER__,
    BUILTIN_DEFINE__pragma,
    BUILTIN_DEFINE_has_include,
    BUILTIN_DEFINE_has_attribute,
};

struct define_node{
    struct token *defined_token;
    struct atom name;
    
    // 
    // Flags:
    u32 is_function_like : 1;
    u32 is_varargs       : 1;
    u32 is_builtin       : 1;
    u32 is_disabled      : 1; // Disabled if we are within its expansion.
    
    // 
    // Builtin defines:
    u32 builtin_define_type : 4;
    s32 define_generation;
    
    union{
        struct define_argument_list arguments; // function-like defines.
        struct token_array cached_expanded_tokens;
    };
    
    smm stringify_count; // The amount of arguments that have to be stringified when evaluating the define.
    
    struct replacement_list{
        struct define_replacement_node *first;
        struct define_replacement_node *last;
    } replacement_list;
    smm token_stack_node_count;
};

//_____________________________________________________________________________________________________________________
// (define) Token Stack Routines

func void push_to_token_stack(struct context *context, struct token_array tokens, smm at, struct define_node *define_to_reenable_on_exit){
    if(context->token_stack.size == context->token_stack.capacity){
        smm new_capacity = 2 * context->token_stack.capacity;
        struct token_stack_node *new_nodes = push_uninitialized_data(&context->scratch, struct token_stack_node, new_capacity);
        memcpy(new_nodes, context->token_stack.nodes, sizeof(*new_nodes) * context->token_stack.capacity);
        context->token_stack.nodes = new_nodes;
        context->token_stack.capacity = new_capacity;
    }
    
    u64 index = context->token_stack.size++;
    struct token_stack_node *new_node = &context->token_stack.nodes[index];
    new_node->tokens = tokens;
    new_node->at = at;
    new_node->define_to_reenable_on_exit = define_to_reenable_on_exit;
}

func struct token *get_current_token_define(struct context *context){
    
    while(true){
        if(context->token_stack.size == context->token_stack.blocked_size) return &globals.invalid_token;
        struct token_stack_node *node = &context->token_stack.nodes[context->token_stack.size-1];
        
        if(node->at >= node->tokens.amount){
            if(node->define_to_reenable_on_exit){
                node->define_to_reenable_on_exit->is_disabled = false;
            }
            
            context->token_stack.size -= 1;
            continue;
        }
        
        return node->tokens.data + node->at;
    }
}

func struct token *next_token_define(struct context *context){
    struct token *ret = get_current_token_define(context);
    
    if(context->token_stack.size != context->token_stack.blocked_size){
        struct token_stack_node *node = &context->token_stack.nodes[context->token_stack.size-1];
        // get_current_token just made sure this is true!
        assert(node->at < node->tokens.amount);
        node->at++;    
    }
    
    return ret;
}

func struct token *expect_token_define(struct context *context, struct token *site, enum token_type type, char *error){
    struct token *token = get_current_token_define(context);
    if(token->type != type){
        report_syntax_error(context, site, error);
        return token;
    }
    return next_token_define(context);
}

func struct token *peek_token_define(struct context *context, enum token_type type){
    struct token *token = get_current_token_define(context);
    if(token->type == type){
        return token;
    }
    return null;
}

func struct token *peek_token_eat_define(struct context *context, enum token_type type){
    struct token *token = get_current_token_define(context);
    if(token->type == type){
        return next_token_define(context);
    }
    return null;
}

func b32 skip_until_tokens_are_balanced_define(struct context *context, struct token *initial_token, enum token_type open, enum token_type closed, char *error){
    if(!initial_token){
        initial_token = next_token_define(context);
    }
    
    u64 count = 1;
    while(true){
        struct token *token = next_token_define(context);
        
        if(token->type == TOKEN_invalid){
            // :Error this should report the beginning and the end
            report_error(context, initial_token, error);
            return false;
        }else if(token->type == closed){
            if (--count == 0) break;
        }else if(token->type == open){
            count++;
        }
    }
    
    return true;
}

func void eat_whitespace_and_comments_define(struct context *context){
    smm did_something;
    do{
        did_something = (smm)peek_token_eat_define(context, TOKEN_whitespace);
    }while(did_something);
}

func void eat_whitespace_comments_and_newlines_define(struct context *context){
    smm did_something;
    do{
        did_something  = (smm)peek_token_eat_define(context, TOKEN_whitespace);
        did_something |= (smm)peek_token_eat_define(context, TOKEN_newline);
    }while(did_something);
}

//_____________________________________________________________________________________________________________________
// Include Stack Routines

func void push_to_include_stack(struct context *context, struct raw_token_array tokens, struct file *file, smm parent_include_record_index, u8 *site){
    
    struct compilation_unit *compilation_unit = context->current_compilation_unit;
    
    dynarray_maybe_grow(struct include_record, context->arena, compilation_unit->include_records, compilation_unit->amount_of_include_records, compilation_unit->include_records_capacity);
    
    u64 include_record_index = compilation_unit->amount_of_include_records++;
    struct include_record *include_record = &compilation_unit->include_records[include_record_index];
    include_record->file = file;
    include_record->parent_include_index = (u32)parent_include_record_index;
    include_record->include_token = site;
    
    if(context->include_stack.size == context->include_stack.capacity){
        smm new_capacity = 2 * context->include_stack.capacity;
        struct include_stack_node *new_nodes = push_uninitialized_data(&context->scratch, struct include_stack_node, new_capacity);
        memcpy(new_nodes, context->include_stack.nodes, sizeof(*new_nodes) * context->include_stack.capacity);
        context->include_stack.nodes = new_nodes;
        context->include_stack.capacity = new_capacity;
    }
    
    u64 index = context->include_stack.size++;
    struct include_stack_node *new_node = &context->include_stack.nodes[index];
    new_node->tokens = tokens;
    new_node->file = file;
    new_node->include_record_index = include_record_index;
    new_node->at = 0;
    new_node->offset = 0;
    
    
    if(file->tokens.size && file->tokens.data[file->tokens.size-1].type == TOKEN_error){
        struct raw_token error_token = file->tokens.data[file->tokens.size-1];
        if(error_token.size >= 2){
            struct string string = create_string(file->contents.data + file->contents.size - error_token.size, 2);
            if(string_match(string, string("/*"))){
                struct token token = {
                    .type = TOKEN_error,
                    .location_index = (u32)(context->current_compilation_unit->amount_of_include_records-1),
                    .atom = atom_for_string(string),
                };
                
                report_error(context, &token, "Unterminated block comment.");
            }
        }
    }
}

func struct token get_current_token_raw(struct context *context){
    
    while(true){
        if(context->include_stack.size == 0){
            return (struct token){0};
        }
        
        struct include_stack_node *node = &context->include_stack.nodes[context->include_stack.size-1];
        
        if(node->at >= node->tokens.amount){
            context->include_stack.size -= 1;
            continue;
        }
        
        struct raw_token *raw = (node->tokens.data + node->at);
        
        struct token ret = {
            .type = raw->type,
            .location_index = (s32)node->include_record_index,
            .data = node->file->contents.data + node->offset,
            .size = raw->size,
        };
        
        if(ret.type == TOKEN_identifier){
            ret.string_hash = (u32)atom_hash((struct string){.data = ret.data, .size = (u32)ret.size});
        }
        
        return ret;
    }
}

func struct token next_token_raw(struct context *context){
    struct token ret = get_current_token_raw(context);
    
    if(context->include_stack.size != 0){
        struct include_stack_node *node = &context->include_stack.nodes[context->include_stack.size-1];
        // get_current_token just made sure this is true!
        assert(node->at < node->tokens.amount);
        node->at++;    
        
        node->offset += ret.size;
    }
    
    return ret;
}

func struct token expect_token_raw(struct context *context, struct token *site, enum token_type type, char *error){
    struct token token = get_current_token_raw(context);
    if(token.type != type){
        report_syntax_error(context, site, error);
        return token;
    }
    return next_token_raw(context);
}

func int peek_token_raw(struct context *context, enum token_type type){
    struct token token = get_current_token_raw(context);
    return (token.type == type);
}

func int peek_token_eat_raw(struct context *context, enum token_type type){
    struct token token = get_current_token_raw(context);
    if(token.type == type){
        next_token_raw(context);
        return true;
    }
    return false;
}

func void eat_whitespace_and_comments_raw(struct context *context){
    smm did_something;
    do{
        did_something  = (smm)peek_token_eat_raw(context, TOKEN_whitespace);
    }while(did_something);
}

func void eat_whitespace_comments_and_newlines_raw(struct context *context){
    smm did_something;
    do{
        did_something  = (smm)peek_token_eat_raw(context, TOKEN_whitespace);
        did_something |= (smm)peek_token_eat_raw(context, TOKEN_newline);
    }while(did_something);
}

func struct token *push_token_copy(struct memory_arena *arena, struct token token){
    struct token *ret = push_struct(arena, struct token);
    *ret = token;
    return ret;
}

//_____________________________________________________________________________________________________________________
// Defines

func void register_define(struct context *context, struct define_node *new_node){
    
    assert(new_node->name.size != 0);
    
    if(2 * context->define_table.amount + 1 > context->define_table.capacity){
        u64 new_capacity = 2 * max_of(context->define_table.capacity, 256);
        u64 new_mask = new_capacity - 1;
        struct define_slot *new_slots = push_data(&context->scratch, struct define_slot, new_capacity);
        
        for(u64 table_index = 0; table_index < context->define_table.capacity; table_index++){
            struct define_slot slot = context->define_table.slots[table_index];
            
            if(slot.node_index_plus_1){
                for(u64 index = (slot.hash & new_mask);; index = (index + 1) & new_mask){
                    if(new_slots[index].node_index_plus_1 == 0){
                        new_slots[index].hash = slot.hash;
                        new_slots[index].node_index_plus_1 = slot.node_index_plus_1;
                        break;
                    }
                }
            }
        }
        
        context->define_table.capacity = new_capacity;
        context->define_table.slots    = new_slots;
        context->define_table.mask     = new_mask;
    }
    
    if(context->define_table.nodes_amount == context->define_table.nodes_capacity){
        u64 new_capacity = 2 * max_of(context->define_table.nodes_capacity, 256);
        struct define_node **new_nodes = push_uninitialized_data(&context->scratch, struct define_node *, new_capacity);
        if(context->define_table.nodes_amount){
            memcpy(new_nodes, context->define_table.nodes, sizeof(*new_nodes) * context->define_table.nodes_amount);
        }
        context->define_table.nodes = new_nodes;
        context->define_table.nodes_capacity = new_capacity;
    }
    
    u64 node_index = context->define_table.nodes_amount++;
    context->define_table.nodes[node_index] = new_node;
    context->define_table.amount += 1;
    
    struct define_slot *slots = context->define_table.slots;
    u64 mask = context->define_table.mask;
    u32 hash = new_node->name.string_hash;
    
    for(u64 index = (hash & mask);; index = (index + 1) & mask){
        if(slots[index].node_index_plus_1 == 0){
            slots[index].hash = hash;
            slots[index].node_index_plus_1 = (u32)(node_index + 1);
            break;
        }
    }
}

func struct define_node *lookup_define(struct context *context, struct atom name){
    
    struct define_slot *slots = context->define_table.slots;
    u64 mask = context->define_table.mask;
    u32 hash = name.string_hash;
    
    for(u64 index = (hash & mask);; index = (index + 1) & mask){
        struct define_slot *slot = slots + index;
        u32 node_index_plus_1 = slot->node_index_plus_1;
        
        if(!node_index_plus_1) return null;
        
        if(slot->hash == hash){
            struct define_node *node = context->define_table.nodes[node_index_plus_1 - 1];
            if(atoms_match(node->name, name)) return node;
        }
    }
}

func int remove_define(struct context *context, struct atom name){
    struct define_slot *slots = context->define_table.slots;
    u64 mask = context->define_table.mask;
    u32 hash = name.string_hash;
    u64 index = (hash & mask);
    
    // 
    // Find the slot.
    // 
    while(1){
        struct define_slot *slot = slots + index;
        u32 node_index_plus_1 = slot->node_index_plus_1;
        
        if(!node_index_plus_1) return 0; // Not found.
        
        if(slot->hash == hash){
            struct define_node *node = context->define_table.nodes[node_index_plus_1 - 1];
            if(atoms_match(node->name, name)) break;
        }
        
        index = (index + 1) & mask;
    }
    
    // Backward-shift deletion. Move entries whose probe path crosses the hole
    // into it, so lookups can still stop at the first empty slot.
    u64 hole = index;
    u64 scan = index;
    
    while(true){
        scan = (scan + 1) & mask;
        struct define_slot *scan_slot = slots + scan;
        
        if(!scan_slot->node_index_plus_1) break;
        
        u64 home = scan_slot->hash & mask;
        b32 can_move;
        
        if(scan > hole){
            can_move = (home <= hole || home > scan);
        }else{
            can_move = (home <= hole && home > scan);
        }
        
        if(can_move){
            slots[hole] = *scan_slot;
            hole = scan;
        }
    }
    
    slots[hole].node_index_plus_1 = 0;
    context->define_table.amount -= 1;
    return 1;
}

//_____________________________________________________________________________________________________________________

func b32 u8_is_valid_in_c_ident(u8 a){
    // either ascii alpha numeric, $ or utf8 are allowed
    
    static u8 table[0x100] = {
        ['$'] = 1,
        ['_'] = 1,
        ['0'] = 1, 1, 1, 1, 1, 
                1, 1, 1, 1, 1,
        
        ['a'] = 1, 1, 1, 1, 1,
        /**/    1, 1, 1, 1, 1,
        /**/    1, 1, 1, 1, 1,
        /**/    1, 1, 1, 1, 1,
        /**/    1, 1, 1, 1, 1, 1,
        
        ['A'] = 1, 1, 1, 1, 1,
        /**/    1, 1, 1, 1, 1,
        /**/    1, 1, 1, 1, 1,
        /**/    1, 1, 1, 1, 1,
        /**/    1, 1, 1, 1, 1, 1,
        
        [0x80] = 1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,
        [0x90] = 1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,
        [0xA0] = 1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,
        [0xB0] = 1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,
        [0xC0] = 1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,
        [0xD0] = 1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,
        [0xE0] = 1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,
        [0xF0] = 1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,    1, 1, 1, 1,
    };
    
    return table[a]; // u8_is_alpha_numeric(a) || (a == '$') || (a & 0x80);
}

static u64 parse_hex_string_to_u64(struct string *characters, int *overflow){
    
    smm length = characters->size;
    
    u64 value = 0;
    for(smm index = 0; index < characters->size; index++){
        u32 hex = characters->data[index];
        
        u32 number = 0;
        if('9' >= hex && hex >= '0'){
            number = hex - '0';
        }else if('f' >= hex && hex >= 'a'){
            number = hex - 'a' + 10;
        }else if('F' >= hex && hex >= 'A'){
            number = hex - 'A' + 10;
        }else{
            length = index;
            break;
        }
        
        if(value & (15ui64 << 60)) *overflow = true;
        value <<= 4; // multiply by 16
        u64 new_val = value + number;
        if(new_val < value) *overflow = true;
        value = new_val;
    }
    
    string_eat_front(characters, length);
    
    return value;
}

// this expects that the '\' was already removed from 'to_escape'.
static u32 eat_escape_from_string_and_return_codepoint(struct context *context, struct token *token, struct string *to_escape, u32 maximal_value){
    
    assert(to_escape->size); // The string should not end in a '\', how did we get here?
    
    u8 *escape_start = to_escape->data;
    u8 escaped_character = to_escape->data[0];
    string_eat_front(to_escape, 1);
    
    switch(escaped_character){
        
        // simple-escapes-sequence:
        //   \' \" \? \\ \a \b \f \n \r \t \v
        case '\'': return '\''; 
        case '"':  return '"'; 
        case '?':  return '?'; 
        case '\\': return '\\'; 
        case 'a':  return '\a'; 
        case 'b':  return '\b'; 
        case 'f':  return '\f'; 
        case 'n':  return '\n'; 
        case 'r':  return '\r'; 
        case 't':  return '\t'; 
        case 'v':  return '\v'; 
        case 'e':  return 27; // non-standard "Escape" character.
        
        // octal-escape-sequence:
        //    \octal-digit
        //    \octal-digit octal-digit
        //    \octal-digit octal-digit octal-digit
        case '0': case '1': case '2': case '3': case '4':case '5':case '6':case '7':{
            
            u32 value = escaped_character - '0';
            for(u32 index = 1; index < 3; index++){
                if(to_escape->size == 0 || !('0' <= to_escape->data[0] && to_escape->data[0] <= '7')){
                    break;
                }
                
                value = 8 * value + (to_escape->data[0] - '0');
                string_eat_front(to_escape, 1);
            }
            
            // 0 <= value <= 0x1ff = 0o777
            if(value > maximal_value){
                report_error(context, token, "Octal escape '\\%.*s' (0x%x) constant to big for character. Maximal value for character type is 0x%x.", to_escape->data - escape_start, escape_start, value, maximal_value);
            }
            return value;
        }break;
        
        // hexadecimal-escape-sequence
        //    \x hexadecimal-digit
        //    hexadecimal-escape-sequence hexadecimal-digit
        case 'x':{
            
            if(!to_escape->size || !u8_is_hex_number(to_escape->data[0])){    
                report_error(context, token, "Expected at least one digit after '\\x'."); //:Error
                return 0;
            }
            
            int overflow = 0;
            u64 value = parse_hex_string_to_u64(to_escape, &overflow);
            
            if(overflow){
                report_error(context, token, "Encountered integer overflow while parsing hex escape sequence '\\%.*s'.", to_escape->data - escape_start, escape_start);
            }else if(value > maximal_value){
                report_error(context, token, "Hex escape sequence '\\%.*s' (0x%llx) constant to big for character. Maximal value for character type is 0x%x.", to_escape->data - escape_start, escape_start, value, maximal_value);
            }
            return (u32)value;
        }break;
        
        case 'U': case 'u':{
            int size = escaped_character == 'u' ? 4 : 8;
            
            if(to_escape->size < size){
                report_error(context, token, "Unicode code point escape sequence '\\%c' must be followed by %s hex characters.", escaped_character, size == 4 ? "four" : "eight");
                string_eat_front(to_escape, to_escape->size);
                return 0;
            }
            
            struct string hex_chars = string_eat_front(to_escape, size);
            int overflow = 0;
            u64 value = parse_hex_string_to_u64(&hex_chars, &overflow);
            assert(!overflow);
            
            if(hex_chars.size){
                // 
                // If there are still some characters in 'hex_chars' that means 
                // 'parse_hex_string_to_u64' was not able to parse all the characters as hex.
                // Report this as an error.
                // 
                report_error(context, token, "Unicode code point escape sequence '\\%c%.*s' must be followed by %s hex characters, but %c is not a hex character.", escaped_character, hex_chars.size, hex_chars.data, size == 4 ? "four" : "eight", hex_chars.data[0]);
                
                // Return the other characters to the string. They might be a backslash.
                to_escape->size += hex_chars.size;
                to_escape->data -= hex_chars.size;
            }
            
            return (u32)value;
        }break;
        
        default:{
            report_error(context, token, "Unknown escape sequence '\\%c'.", escaped_character);
            return 0;
        }break;
    }
}

u32 utf8_read_codepoint(struct context *context, struct token *token, struct string *string){
    
    u8 leading_character = string->data[0];
    string_eat_front(string, 1);
    
    // Return if the character is in the ascii range.
    if((leading_character & 0b10000000) != 0b10000000) return leading_character;
    
    // Figure out the size of the rune based on the leading ones.
    u32 size = 0; 
    for(u32 bit = 0b01000000; bit; bit >>= 1){
        if(!(bit & leading_character)) break;
        size += 1;
    }
    
    if(size > string->size){
        // :Error
        report_syntax_error(context, token, "Literal contains invalid utf-8.");
        return 0;
    }
    
    // The 'leading character' has 'size + 1' leading ones.
    u32 leading_character_bits = 8 - (size + 1);
    u32 leading_character_mask = (1u << leading_character_bits) - 1;
    
    //
    // The leading character contains the "top" bits of the codepoint.
    // The last byte contains the lowest bits of the codepoint.
    // Each byte after the leading character contains 6 bits of the codepoint.
    //
    u32 shift = 1u << (6 * size);
    u32 codepoint = shift * (leading_character & leading_character_mask);
    shift >>= 6;
    
    for(u32 index = 0; index < size; index++, shift >>= 6){
        u8 character = string->data[index];
        
        if((character & 0b11000000) != 0b10000000){
            report_syntax_error(context, token, "Literal contains invalid utf-8.");
            return 0;
        }
        
        codepoint |= shift * (character & 0b00111111);
    }
    
    string_eat_front(string, size);
    return codepoint;
}

enum string_kind string_prefix_to_kind(struct string prefix){
    
    enum string_kind string_kind = STRING_KIND_invalid;
    
    switch(prefix.size){
        case 0:{
            string_kind = STRING_KIND_utf8;
        }break;
        case 1:{
            if(prefix.data[0] == 'L') string_kind = STRING_KIND_utf16;
            if(prefix.data[0] == 'u') string_kind = STRING_KIND_utf16;
            if(prefix.data[0] == 'U') string_kind = STRING_KIND_utf32;
        }break;
        case 2:{
            if(string_match(prefix, string("u8"))) string_kind = STRING_KIND_utf8;
        }break;
        case 3:{
            if(string_match(prefix, string("u16"))) string_kind = STRING_KIND_utf16;
            if(string_match(prefix, string("u32"))) string_kind = STRING_KIND_utf32;
        }break;
        invalid_default_case();
    }
    
    return string_kind;
}

struct token_and_string{
    struct token *token;
    struct string string;
};

struct string escape_and_convert_string_array(struct context *context, struct token_and_string *strings, smm amount_of_strings, smm total_characters, enum string_kind string_kind){
    
    //
    // The source is assumed to be in utf8:
    // 
    // utf8 works as follows:
    //     | Byte 1 | Byte 2 | Byte 3 | Byte 4 |  Codepoints  |
    //     |________|________|________|________|______________|
    //     |0xxxxxxx|        |        |        |    0 - 7F    |
    //     |110xxxxx|10xxxxxx|        |        |   80 - 7FF   |
    //     |1110xxxx|10xxxxxx|10xxxxxx|        |  800 - FFFF  |
    //     |11110xxx|10xxxxxx|10xxxxxx|10xxxxxx|10000 - 10FFFF|
    // 
    // For codepoint 0x12345 = 0b10010001101000101, the highest bits
    // are in 'Byte 1' the lowest bits are in 'byte 4', hence
    // '0b000_010010_001101_000101' will become:
    //     utf8(11110000 10010010 10001101 10000101)
    //
    // utf16 works as follows:
    //     (word & 0xF800) != 0xD800 -> word (ranges 0 - 0xD7FF and E000 - FFFF)
    // if '(word & 0xF800) == 0xD800' then:
    //     |     word 1     |     word 2     |           Codepoint            |
    //     |________________|________________|________________________________|
    //     |110110yyyyyyyyyy|110111xxxxxxxxxx| yyyyyyyyyyxxxxxxxxxx + 0x10000 |
    // this gives the range 10000 - 10FFFF.
    //
    // utf32 is just a linear encoding of code points.
    //
    
    // :string_kind_is_element_size
    u8 *buffer = push_struct_(context->arena, total_characters * string_kind, string_kind);
    smm buf_size = total_characters; // We have at most one character for every character in the source string.
    smm buf_at = 0;
    
    switch(string_kind){
#define handle_escaping_out(c) { assert(buf_at < buf_size);  buf[buf_at++] = (c); }
        
        case STRING_KIND_utf8:{
            u8 *buf = buffer;
            
            for(u32 string_index = 0; string_index < amount_of_strings; string_index++){
                
                struct token *token     = strings[string_index].token;
                struct string to_escape = strings[string_index].string;
                
                while(to_escape.size){
                    
                    if(to_escape.data[0] != '\\'){
                        //
                        // For utf8 we don't want to do any real processing.
                        // If the user wants his invalid utf8 in there, let them have it.
                        // Just process escapes.
                        //
                        handle_escaping_out(to_escape.data[0]);
                        string_eat_front(&to_escape, 1);
                        continue;
                    }
                    
                    string_eat_front(&to_escape, 1);
                    
                    // Handle escaped newlines.
                    if(string_eat_newline(&to_escape)) continue;
                    
                    // @note: We know the string cannot end in a backslash, 
                    //        so the next character is fine to read.
                    
                    // The escapes \u and \U need reencoding.
                    int needs_encoding = (to_escape.data[0]|32) == 'u';
                    
                    u32 codepoint = eat_escape_from_string_and_return_codepoint(context, token, &to_escape, 0xff);
                    
                    if(needs_encoding){
                        if(codepoint < 0x80){
                            handle_escaping_out((u8)codepoint);
                            continue;
                        }
                        
                        // 
                        // Figure out how many bits are set.
                        u32 bit_size = 32 - count_leading_zeros32(codepoint);
                        
                        // 
                        // We can fit 6-bits per byte of utf-8, except the first one.
                        // We calculate the minimum amount of trailing bytes, 
                        // and how many bits do not fit.
                        // 
                        u32 utf8_bytes = bit_size / 6;
                        u32 utf8_bits  = bit_size % 6;
                        
                        // 
                        // utf8 sets one bit per byte in the leading byte, plus we need one zero.
                        if((utf8_bytes + /*count the leading byte*/1) + /*need a separating zero*/1 + utf8_bits > 8){
                            // We could not fit the utf8_bits.
                            utf8_bytes += 1;
                        }
                        
                        // The 'size_mask' has one bit set per byte in the encoding, including the leading byte.
                        // The mask is shifted to be the top bits of the leading byte.
                        u8 size_mask = ((1 << (utf8_bytes + 1)) - 1) << (8 - (utf8_bytes + 1));
                        
                        
                        //
                        // The leading character contains the "top" bits of the codepoint.
                        // The last byte contains the lowest bits of the codepoint.
                        // Each byte after the leading character contains 6 bits of the codepoint.
                        //
                        u8 leading_byte = (u8)(size_mask | (codepoint >> (6 * utf8_bytes)));
                        handle_escaping_out(leading_byte);
                        
                        u32 shift = 6 * (utf8_bytes - 1);
                        for(u32 index = 0; index < utf8_bytes; index++, shift -= 6){
                            u8 bits = 0x80 | ((codepoint >> shift) & 0b00111111);
                            handle_escaping_out(bits);
                        }
                    }else{
                        // Allow for specifying invalid utf8 with \x<hex> and \0<octal>
                        handle_escaping_out((u8)codepoint);
                    }
                }
            }
        }break;
        
        case STRING_KIND_utf16:{
            u16 *buf = (u16 *)buffer;
            
            for(u32 string_index = 0; string_index < amount_of_strings; string_index++){
                
                struct token *token     = strings[string_index].token;
                struct string to_escape = strings[string_index].string;
                
                while(to_escape.size){
                    if(to_escape.data[0] != '\\'){
                        u32 codepoint = utf8_read_codepoint(context, token, &to_escape);
                        
                        if((0xD800 <= codepoint && codepoint < 0xE000) || codepoint >= 0x100000){
                            // invalid unicode range for utf-16... Its fine, noone will ever see this message
                            report_error(context, token, "This contains codepoint 0x%x, which is not encodable in utf-16.", codepoint);
                            codepoint = 'A';
                        }
                        
                        if(codepoint < 0x10000){
                            handle_escaping_out((u16)codepoint);
                        }else{
                            codepoint = codepoint - 0x10000;
                            assert(codepoint < 0x100000);
                            
                            // first the high bits, then the low bits
                            handle_escaping_out(0xD800 | ((codepoint >> 10) & 0b1111111111));
                            handle_escaping_out(0xDD00 | ((codepoint >>  0) & 0b1111111111));
                        }
                        continue;
                    }
                    
                    string_eat_front(&to_escape, 1);
                    
                    // Handle escaped newlines.
                    if(string_eat_newline(&to_escape)) continue;
                    
                    // @note: We know the string cannot end in a backslash, 
                    //        so the next character is fine to read.
                    
                    // The escapes \u and \U need reencoding.
                    int needs_encoding = (to_escape.data[0]|32) == 'u';
                    
                    u32 codepoint = eat_escape_from_string_and_return_codepoint(context, token, &to_escape, 0xffff);
                    
                    if(needs_encoding){
                        // 
                        // @cleanup: copy and paste from above.
                        // 
                        
                        if(0xD800 <= codepoint && codepoint < 0xE000){
                            // invalid unicode range for utf-16... Its fine, noone will ever see this message
                            report_error(context, token, "This contains codepoint 0x%x, which is not encodable in utf-16.", codepoint);
                        }
                        
                        if(codepoint < 0x10000){
                            handle_escaping_out((u16)codepoint);
                        }else{
                            codepoint = codepoint - 0x10000;
                            assert(codepoint < 0x100000);
                            
                            // first the high bits, then the low bits
                            handle_escaping_out(0xD800 | ((codepoint >> 10) & 0b1111111111));
                            handle_escaping_out(0xDD00 | ((codepoint >>  0) & 0b1111111111));
                        }
                    }else{
                        // Allow the user to specify invalid utf-16 through escapes!
                        handle_escaping_out((u16)codepoint);
                    }
                }
            }
        }break;
        
        case STRING_KIND_utf32:{
            u32 *buf = (void *)(buffer + buf_at * string_kind);
            
            for(u32 string_index = 0; string_index < amount_of_strings; string_index++){
                
                struct token *token     = strings[string_index].token;
                struct string to_escape = strings[string_index].string;
                
                while(to_escape.size){
                    if(to_escape.data[0] != '\\'){
                        u32 codepoint = utf8_read_codepoint(context, token, &to_escape);
                        handle_escaping_out(codepoint);
                        continue;
                    }
                    
                    string_eat_front(&to_escape, 1);
                    
                    // Handle escaped newlines.
                    if(string_eat_newline(&to_escape)) continue;
                    
                    u32 codepoint = eat_escape_from_string_and_return_codepoint(context, token, &to_escape, 0xffffffff);
                    handle_escaping_out((u32)codepoint);
                }
            }
        }break;
        
        invalid_default_case();
#undef handle_escaping_out
    }
    
    // @cleanup: Decalloctate excess if possible?
    struct string escaped_string = {
        .data = buffer,
        .size = buf_at * string_kind,
    };
    
    return escaped_string;
}


// return buffer is in 'context->scratch'
func struct escaped_string handle_escaping(struct context *context, struct token *token){
    assert(token->type == TOKEN_string_literal || token->type == TOKEN_character_literal);
    
    struct string to_escape = token_get_string(token);
    
    u8 delimiter = token->type == TOKEN_string_literal ? '"' : '\'';
    struct string prefix = eat_until_char(&to_escape, delimiter, /*eat_delimiter*/false);
    
    enum string_kind string_kind = string_prefix_to_kind(prefix);
    
    to_escape = strip_quotes(to_escape);
    
    struct token_and_string token_and_string = {
        .string = to_escape,
        .token  = token,
    };
    
    struct escaped_string ret = {
        .string = escape_and_convert_string_array(context, &token_and_string, 1, to_escape.size, string_kind),
        .string_kind = string_kind,
    };
    
    return ret;
}

struct parsed_integer{
    u64 value;
    
    enum number_kind{
        NUMBER_KIND_invalid,
        
        NUMBER_KIND_int,
        NUMBER_KIND_long,
        NUMBER_KIND_long_long,
        
        NUMBER_KIND_unsigned,
        NUMBER_KIND_unsigned_long,
        NUMBER_KIND_unsigned_long_long,
        
        NUMBER_KIND_s8,  // i8
        NUMBER_KIND_s16, // i16
        NUMBER_KIND_s32, // i32
        NUMBER_KIND_s64, // i64
        
        NUMBER_KIND_u8,  // ui8
        NUMBER_KIND_u16, // ui16
        NUMBER_KIND_u32, // ui32
        NUMBER_KIND_u64, // ui64
        
        NUMBER_KIND_float32,
        NUMBER_KIND_float64,
    }number_kind;
};

func enum number_kind parse_integer_suffix(struct string suffix){
    switch(suffix.size){
        case 0: return NUMBER_KIND_int;
        case 1:{
            if((suffix.data[0]|32) == 'u') return NUMBER_KIND_unsigned;
            if((suffix.data[0]|32) == 'l') return NUMBER_KIND_long;
        }break;
        case 2:{
            if(string_match_case_insensitive(suffix, string("ul"))) return NUMBER_KIND_unsigned_long;
            if(string_match_case_insensitive(suffix, string("lu"))) return NUMBER_KIND_unsigned_long;
            if(string_match_case_insensitive(suffix, string("ll"))) return NUMBER_KIND_long_long;
            if(string_match_case_insensitive(suffix, string("i8"))) return NUMBER_KIND_s8;
        }break;
        case 3:{
            if(string_match_case_insensitive(suffix, string("i16"))) return NUMBER_KIND_s16;
            if(string_match_case_insensitive(suffix, string("i32"))) return NUMBER_KIND_s32;
            if(string_match_case_insensitive(suffix, string("i64"))) return NUMBER_KIND_s64;
            
            if(string_match_case_insensitive(suffix, string("ui8"))) return NUMBER_KIND_u8;
            
            if(string_match_case_insensitive(suffix, string("ull"))) return NUMBER_KIND_unsigned_long_long;
            if(string_match_case_insensitive(suffix, string("llu"))) return NUMBER_KIND_unsigned_long_long;
        }break;
        case 4:{
            if(string_match_case_insensitive(suffix, string("ui16"))) return NUMBER_KIND_u16;
            if(string_match_case_insensitive(suffix, string("ui32"))) return NUMBER_KIND_u32;
            if(string_match_case_insensitive(suffix, string("ui64"))) return NUMBER_KIND_u64;
        }break;
    }
    
    return NUMBER_KIND_invalid;
}


// @cleanup: for now its fine, but we disregard the suffix here. We could try to unite this with
//           the parsing code even more.

func struct parsed_integer parse_base10_literal(struct context *context, struct token *lit_token){
    struct parsed_integer ret = zero_struct;
    
    b32 report_overflow = false;
    smm suffix_start = lit_token->size;
    
    u64 val = 0;
    for(smm i = 0; i < lit_token->size; i++){
        if(lit_token->data[i] == '\'') continue;
        
        u32 number = (lit_token->data[i] - '0');
        if(number > 9){
            suffix_start = i;
            break;
        }
        
        if((val >> 32) * 10 > max_u32) report_overflow = true;
        val *= 10;
        
        u64 new_val = val + number;
        if(new_val < val) report_overflow = true;
        val = new_val;
    }
    
    if(report_overflow){
        report_warning(context, WARNING_compile_time_overflow, lit_token, "Compile time overflow.");
    }
    
    ret.value = val;
    struct string suffix = create_string(lit_token->data + suffix_start, lit_token->size - suffix_start);
    ret.number_kind = parse_integer_suffix(suffix);
    
    if(ret.number_kind == NUMBER_KIND_invalid){
        report_error(context, lit_token, "Invalid suffix '%.*s' on integer literal.", suffix.size, suffix.data);
    }
    
    return ret;
}

func struct parsed_integer parse_binary_literal(struct context *context, struct token *lit_token){
    struct parsed_integer ret = zero_struct;
    
    b32 report_overflow = false;
    smm suffix_start = lit_token->size;
    assert(lit_token->data[0] == '0');
    assert(lit_token->data[1] == 'b' || lit_token->data[1] == 'B');
    
    if(lit_token->size == 2){
        report_error(context, lit_token, "Incomplete binary literal.");
    }
    
    u64 val = 0;
    for(smm i = 2; i < lit_token->size; i++){
        if(lit_token->data[i] == '\'') continue;
        
        u32 bin = lit_token->data[i] - '0';
        if(bin > 1) {
            suffix_start = i;
            break; // only allow '0' and '1'
        }
        
        if(val & 0x8000000000000000ull) report_overflow = true;
        val = (val << 1) | bin;
    }
    
    if(report_overflow){
        report_warning(context, WARNING_compile_time_overflow, lit_token, "Compile time overflow.");
    }
    
    struct string suffix = create_string(lit_token->data + suffix_start,
            lit_token->size - suffix_start);
    ret.number_kind = parse_integer_suffix(suffix);
    ret.value = val;
    
    if(ret.number_kind == NUMBER_KIND_invalid){
        report_error(context, lit_token, "Invalid suffix '%.*s' on hex literal.", suffix.size, suffix.data);
    }
    
    return ret;
}

func struct parsed_integer parse_octal_literal(struct context *context, struct token *lit_token){
    struct parsed_integer ret = zero_struct;
    
    b32 report_overflow = false;
    smm suffix_start = lit_token->size;
    assert(lit_token->data[0] == '0');
    
    smm start = 1;
    if(lit_token->data[1] == 'o' || lit_token->data[1] == 'O'){
        start = 2;
    }
    
    if(lit_token->size == start){
        report_error(context, lit_token, "Incomplete octal literal.");
    }
    
    u64 val = 0;
    for(smm i = start; i < lit_token->size; i++){
        if(lit_token->data[i] == '\'') continue;
        
        u32 oct = lit_token->data[i] - '0';
        if(oct > 7) {
            if(oct == 8 || oct == 9){
                if(start == 1){
                    report_error(context, lit_token, "Because of the leading 0, this is an octal constant. The '%d' is not valid in base 8.", oct);
                }else{
                    report_error(context, lit_token, "This is an octal constant. The '%d' is not valid in base 8.", oct);
                }
            }
            
            suffix_start = i;
            break; // only allow '0 to 7'
        }
        
        if(val & 0x7000000000000000ull) report_overflow = true;
        val = (val * 8) + oct;
    }
    
    if(report_overflow){
        report_warning(context, WARNING_compile_time_overflow, lit_token, "Compile time overflow.");
    }
    
    if(warning_enabled[WARNING_octal_constant_used]){
        for(; start < lit_token->size; start++){
            if(lit_token->data[start] != '0') break;
        }
        
        if(start + 1 < suffix_start){
            report_warning(context, WARNING_octal_constant_used, lit_token, "Octal constant used, use 0o<octal> to squelch this warning.");
        }
    }
    
    struct string suffix = create_string(lit_token->data + suffix_start, lit_token->size - suffix_start);
    ret.number_kind = parse_integer_suffix(suffix);
    ret.value = val;
    
    if(ret.number_kind == NUMBER_KIND_invalid){
        report_error(context, lit_token, "Invalid suffix '%.*s' on hex literal.", suffix.size, suffix.data);
    }
    
    return ret;
}

func struct parsed_integer parse_hex_literal(struct context *context, struct token *lit_token){
    struct parsed_integer ret = zero_struct;
    
    struct string literal = token_get_string(lit_token);
    
    assert(literal.data[0] == '0' && (literal.data[1]|32) == 'x');
    
    if(literal.size == 2){
        report_error(context, lit_token, "Incomplete hex literal.");
    }
    
    string_eat_front(&literal, 2);
    
    b32 report_overflow = false;
    
    smm length = literal.size;
    
    u64 value = 0;
    for(smm index = 0; index < literal.size; index++){
        u32 hex = literal.data[index];
        if(hex == '\'') continue;
        
        u32 number = 0;
        if('9' >= hex && hex >= '0'){
            number = hex - '0';
        }else if('f' >= hex && hex >= 'a'){
            number = hex - 'a' + 10;
        }else if('F' >= hex && hex >= 'A'){
            number = hex - 'A' + 10;
        }else{
            length = index;
            break;
        }
        
        if(value & (15ui64 << 60)) report_overflow = true;
        value <<= 4; // multiply by 16
        u64 new_val = value + number;
        if(new_val < value) report_overflow = true;
        value = new_val;
    }
    
    string_eat_front(&literal, length);
    
    if(report_overflow){
        report_warning(context, WARNING_compile_time_overflow, lit_token, "Compile time overflow.");
    }
    
    ret.number_kind = parse_integer_suffix(literal);
    ret.value = value;
    
    if(ret.number_kind == NUMBER_KIND_invalid){
        report_error(context, lit_token, "Invalid suffix '%.*s' on hex literal.", literal.size, literal.data);
    }
    
    return ret;
}

func struct parsed_integer parse_integer_literal(struct context *context, struct token *lit_token){
    if(lit_token->size >= 2 && lit_token->data[0] == '0'){
        if((lit_token->data[1]|32) == 'x'){
            return parse_hex_literal(context, lit_token);
        }else if((lit_token->data[1]|32) == 'b'){
            return parse_binary_literal(context, lit_token);
        }else{
            return parse_octal_literal(context, lit_token);
        }
    }else{
        return parse_base10_literal(context, lit_token);
    }
}


// @cleanup: get rid of this function!
//           and also 'parse_integer' maybe.
//           At least most of the uses.
func struct parsed_integer parse_character_literal(struct context *context, struct token *lit_token){
    struct parsed_integer ret = zero_struct;
    
    struct escaped_string escaped = handle_escaping(context, lit_token);
    
    if(escaped.string.size > 8){
        report_error(context, lit_token, "Character literal is too big.");
    }else if(escaped.string.size == 0){
        report_error(context, lit_token, "Empty character constant is not allowed.");
    }
    
    u64 value = 0;
    for(smm i = 0; i < escaped.string.size; i++){
        value <<= 8;
        value += escaped.string.data[i];
    }
    
    ret.value = value;
    switch(escaped.string_kind){
        case STRING_KIND_utf8:  ret.number_kind = NUMBER_KIND_s8;  break;
        case STRING_KIND_utf16: ret.number_kind = NUMBER_KIND_u16; break;
        case STRING_KIND_utf32: ret.number_kind = NUMBER_KIND_u32; break;
        default: ret.number_kind = NUMBER_KIND_invalid; break;
    }
    
    return ret;
}

//_____________________________________________________________________________________________________________________

func struct raw_token_array tokenize_raw(struct context *context, struct string string){
    
    if(!string.size) return (struct raw_token_array)zero_struct;
    
    begin_counter(context, tokenize_raw);
    
    // There is at most one token per byte.
    struct raw_token *tokens = push_uninitialized_data(context->arena, struct raw_token, string.size);
    
    u8 *start = (u8 *)string.data;
    u8 *end = (u8 *)(string.data + string.size);
    
    int state = 0;
    u64 out = 0;
    
    u8 *s = start;
    for(; s + 8 < end; s += 8){
        
        u8 c0 = s[0];
        u8 c1 = s[1];
        u8 c2 = s[2];
        u8 c3 = s[3];
        u8 c4 = s[4];
        u8 c5 = s[5];
        u8 c6 = s[6];
        u8 c7 = s[7];
        
        u32 state0 = state;
        u32 state1 = dfa[c0][state0];
        u32 state2 = dfa[c1][state1];
        u32 state3 = dfa[c2][state2];
        u32 state4 = dfa[c3][state3];
        u32 state5 = dfa[c4][state4];
        u32 state6 = dfa[c5][state5];
        u32 state7 = dfa[c6][state6];
        u32 state8 = dfa[c7][state7];
        state = state8;
        
        u32 info1 = dfa_info[c0][state0];
        u32 info2 = dfa_info[c1][state1];
        u32 info3 = dfa_info[c2][state2];
        u32 info4 = dfa_info[c3][state3];
        u32 info5 = dfa_info[c4][state4];
        u32 info6 = dfa_info[c5][state5];
        u32 info7 = dfa_info[c6][state6];
        u32 info8 = dfa_info[c7][state7];
        
        out += (info1 >> 7) & 1; tokens[out].size += 1; tokens[out].type = (u8)(info1 & 0x3f); out += (info1 >> 6) & 1;
        out += (info2 >> 7) & 1; tokens[out].size += 1; tokens[out].type = (u8)(info2 & 0x3f); out += (info2 >> 6) & 1;
        out += (info3 >> 7) & 1; tokens[out].size += 1; tokens[out].type = (u8)(info3 & 0x3f); out += (info3 >> 6) & 1;
        out += (info4 >> 7) & 1; tokens[out].size += 1; tokens[out].type = (u8)(info4 & 0x3f); out += (info4 >> 6) & 1;
        out += (info5 >> 7) & 1; tokens[out].size += 1; tokens[out].type = (u8)(info5 & 0x3f); out += (info5 >> 6) & 1;
        out += (info6 >> 7) & 1; tokens[out].size += 1; tokens[out].type = (u8)(info6 & 0x3f); out += (info6 >> 6) & 1;
        out += (info7 >> 7) & 1; tokens[out].size += 1; tokens[out].type = (u8)(info7 & 0x3f); out += (info7 >> 6) & 1;
        out += (info8 >> 7) & 1; tokens[out].size += 1; tokens[out].type = (u8)(info8 & 0x3f); out += (info8 >> 6) & 1;
    }
    
    for(; s < end; s += 1){
        u8 c = s[0];
        u32 next_state = dfa[c][state];
        u32 state_info = dfa_info[c][state];
        state = next_state;
        
        out += (state_info >> 7) & 1; 
        tokens[out].size += 1; 
        tokens[out].type = (u8)(state_info & 0x3f); 
        out += (state_info >> 6) & 1;
    }
    
    if(tokens[out].type){
        out += 1;
    }
    
    struct raw_token_array token_array = {
        .data = tokens,
        .size = out,
    };
    
    context->arena->current = (u8 *)(tokens + out);
    
    end_counter(context, tokenize_raw);
    return token_array;
}

func struct token *expand_define(struct context *context, struct token *token_to_expand, struct define_node *define, struct macro_expansion_record *macro_expansion_record){
    
    if(define->is_builtin){
        
        switch(define->builtin_define_type){
            case BUILTIN_DEFINE__pragma:{
                // :microsoft_extension
                // for now unsupported, just skip all the tokens, such that they do not get emitted
                eat_whitespace_and_comments_define(context);
                struct token *open_paren = expect_token_define(context, token_to_expand, TOKEN_open_paren, "Expected a '(' after builtin macro '__pragma'.");
                if(!open_paren) return null;
                
                eat_whitespace_and_comments_define(context);
                
                
                if(peek_token_define(context, TOKEN_string_literal)){
                    
                    // C99 _Pragma operator: _Pragma("...")
                    
                    struct token *string_literal = next_token_define(context);
                    eat_whitespace_and_comments_define(context);
                    
                    report_warning(context, WARNING_unsupported_pragma, string_literal, "_Pragma(\"<string>\") currently ignored.");
                    
                    expect_token_define(context, token_to_expand, TOKEN_closed_paren, "Expected ')' after _Pragma(\"<string>\").");
                    return null;
                }
                
                struct token *pragma_directive = expect_token_define(context, token_to_expand, TOKEN_identifier, "Expected a directive after '__pragma('.");
                
                if(atoms_match(pragma_directive->atom, globals.pragma_pack)){
                    
                    struct token *base = push_uninitialized_data(&context->scratch, struct token, 0);
                    
                    struct token *pragma_pack_token = push_struct(&context->scratch, struct token); // I think we need to copy here because the 'pragma_directive' could be in a define or something, not sure.
                    *pragma_pack_token = *pragma_directive;
                    pragma_pack_token->type = TOKEN_pragma_pack;
                    
                    u64 count = 1;
                    while(true){
                        struct token *token = next_token_define(context);
                        
                        if(token->type == TOKEN_invalid){
                            // :Error this should report the beginning and the end
                            report_error(context, open_paren, "Unmatched '(' after '__pragma('.");
                            return null;
                        }else if(token->type == TOKEN_closed_paren){
                            if (--count == 0) break;
                        }else if(token->type == TOKEN_open_paren){
                            count++;
                        }
                        
                        *push_uninitialized_struct(&context->scratch, struct token) = *token;
                    }
                    
                    u64 size = push_uninitialized_data(&context->scratch, struct token, 0) - base;
                    
                    struct token_array token_array = {.data = base, .size = size };
                    push_to_token_stack(context, token_array, 0, null);
                }else{
                    skip_until_tokens_are_balanced_define(context, open_paren, TOKEN_open_paren, TOKEN_closed_paren, "Unmatched '(' after '__pragma('.");
                    report_warning(context, WARNING_unsupported_pragma, pragma_directive, "Unsupported __pragma ignored.");
                }
                
                return null;
            }break;
            case BUILTIN_DEFINE_defined:{
                if(!context->in_static_if_condition) return token_to_expand;
                
                //
                // defined() macro. We first parse the invocation, it should be 'defined <macro>' or 'defined (<macro>)'.
                // if it is, disable '<macro>', push a token stack node with the '<macro>' or '(<macro>)' 
                // and return the 'defined' token.
                //                                                                                      14.06.2022
                
                eat_whitespace_and_comments_define(context);
                struct token *open_paren = peek_token_eat_define(context, TOKEN_open_paren);
                
                eat_whitespace_and_comments_define(context);
                struct token *identifier = peek_token_eat_define(context, TOKEN_identifier);
                if(!identifier){
                    report_error(context, token_to_expand, "Builtin macro 'defined' expected an identifier following it. Possible invocations are 'defined <identifier>' and 'defined(<identifer>)'.");
                    return null;
                }
                
                struct token *tokens = null;
                smm amount_of_tokens = 0;
                
                if(open_paren){
                    eat_whitespace_and_comments_define(context);
                    struct token *closed_paren = peek_token_eat_define(context, TOKEN_closed_paren);
                    if(!closed_paren){
                        report_error(context, token_to_expand, "Builtin macro 'defined' expected exactly one identifier in its argument list. Possible invocations are 'defined <identifier>' and 'defined(<identifier>)'.");
                        return null;
                    }
                    
                    // @cleanup: is there a reason to have the '(' and the ')'?
                    tokens = push_uninitialized_data(&context->scratch, struct token, 3);
                    tokens[0] = *open_paren;
                    tokens[1] = *identifier;
                    tokens[2] = *closed_paren;
                    amount_of_tokens = 3;
                }else{
                    tokens = identifier;
                    amount_of_tokens = 1;
                }
                
                //
                // We are good, push a token stack node
                //
                
                struct define_node *define_to_disable = lookup_define(context, identifier->atom);
                if(define_to_disable && define_to_disable->is_disabled) define_to_disable = null;
                
                if(define_to_disable){
                    define_to_disable->is_disabled = true;
                }
                
                struct token_array token_array = {.data = tokens, .size = amount_of_tokens };
                push_to_token_stack(context, token_array, 0, define_to_disable);
                
                return token_to_expand;
            }break;
            case BUILTIN_DEFINE_has_attribute:
            case BUILTIN_DEFINE_has_include:{
                // Don't treat these as anything special, we handle it in the static if case.
                // We need `#if defined(__has_include)` to be true.
                return token_to_expand;
            }break;
            case BUILTIN_DEFINE___FILE__:
            case BUILTIN_DEFINE___LINE__:
            case BUILTIN_DEFINE___COUNTER__:{
                struct token *token = push_uninitialized_struct(&context->scratch, struct token);
                token->string_hash = 0;
                token->location_index  = macro_expansion_record->macro_expansion_index;
                
                u32 file_index = macro_expansion_record->file_index;
                
                if(define->builtin_define_type == BUILTIN_DEFINE___FILE__){
                    struct string file_name = strip_file_path(string_from_cstring(globals.file_table.data[file_index]->absolute_file_path));
                    
                    struct string quoted_format_string = push_format_string(context->arena, "\"%.*s\"", file_name.size, file_name.data);
                    
                    token->type = TOKEN_string_literal;
                    token->data = quoted_format_string.data;
                    token->size = (u32)quoted_format_string.size;
                }else if(define->builtin_define_type == BUILTIN_DEFINE___LINE__){
                    struct token_location_information location = get_location_for_token(context->arena, context->current_compilation_unit, token);
                    
                    struct string integer_literal_string = push_format_string(context->arena, "%u", location.line);
                    
                    token->type = TOKEN_integer_literal;
                    token->data = integer_literal_string.data;
                    token->size = (u32)integer_literal_string.size;
                }else if(define->builtin_define_type == BUILTIN_DEFINE___COUNTER__){
                    struct string integer_literal_string = push_format_string(context->arena, "%u", context->counter_define_value++);
                    
                    token->type = TOKEN_integer_literal;
                    token->data = integer_literal_string.data;
                    token->size = (u32)integer_literal_string.size;
                }
                
                return token;
            }break;
            invalid_default_case();
        }
        invalid_code_path;
    }
    
    struct token_array *argument_token_arrays    = null; // define->arguments.count long
    struct token_array *expanded_argument_tokens = null; // define->arguments.count long
    struct string      *stringified_arguments    = null; // define->stringify_count long
    
    if(define->is_function_like){
        
        struct token *open_paren = next_token_define(context);
        assert(open_paren->type == TOKEN_open_paren); // This should have been ensured by the outside.
        
        if(sll_is_empty(define->arguments)){
            eat_whitespace_and_comments_define(context);
            
            if(!peek_token_eat_define(context, TOKEN_closed_paren)){
                begin_error_report(context);
                report_error(context, token_to_expand, "Function-like define takes zero arguments. Expected ')'.");
                report_error(context, define->defined_token, "... Here is the define.");
                end_error_report(context);
            }
            
            goto skip_define_argument_parsing_because_the_define_has_no_arguments;
        }
        
        if(sll_is_empty(define->replacement_list)){
            // 
            // Fast-path for empty replacement lists.
            // Simply skip the tokens that make up the define.
            // Apparently, this makes up 34% off all defines when compiling the raddebugger.
            // 
            
            smm paren_depth = 1;
            
            while(true){
                struct token *token = next_token_define(context);
                
                if(token->type == TOKEN_open_paren){
                    paren_depth += 1;
                }else if(token->type == TOKEN_closed_paren){
                    paren_depth -= 1;
                    if(paren_depth == 0) break;
                }else if(token->type == TOKEN_invalid){
                    report_error(context, token_to_expand, "Expected a ')' while collecting arguments for macro expansion.");
                    return null;
                }
            }
            goto skip_define_argument_parsing_because_the_define_has_no_replacement_list;
        }
        
        
        // @note: this is not on 'arg' below anymore, as we might expand the same define for some of the arguments,
        //        which would ruin the pointers.
        argument_token_arrays    = push_uninitialized_data(&context->scratch, struct token_array, define->arguments.count);
        expanded_argument_tokens = push_uninitialized_data(&context->scratch, struct token_array, define->arguments.count);
        stringified_arguments    = push_uninitialized_data(&context->scratch, struct string,      define->stringify_count);
        
        
        //
        // collect the arguments into the 'argument_token_arrays'
        //
        {
            // argument_token_arrays need to retain whitespace information
            //
            // if '#define print(arg) printf("%s", arg)' and '#define stringify(a) #a'
            // then when we evaluate 'print(stringify(a))' we have no information 
            // on whether 'arg' needs to be strigified. Now if we strip all whitespace from within arg,
            // stringify(a + b) -> stringify(a+b), which would then evaluate to '"a+b"' but we want
            // "a + b".
            // Thus we need to keep the whitespaces (in the minimized form) in the 'argument_token_arrays'.
            // Here we also have to keep in mind that leading and trailing whitespace should be deleted,
            // i.e stringify(   a + b    ) = "a + b".
            //                                                                        16.06.2022
            
            //
            // Delete leading whitespace of the first argument.
            //
            eat_whitespace_comments_and_newlines_define(context); 
            
            //
            // @WARNING: Daisy-Chain these tokens. This is fine as all arenas are fixed size now.
            //
            smm amount = 0;
            struct token *array = push_data(&context->scratch, struct token, 0);
            
            struct define_argument *arg = define->arguments.first;
            smm paren_depth = 1;
            
            u8 *argument_stringified_start = arena_current(context->arena);
            struct token *last_was_whitespace = null;
            
            if(define->stringify_count){
                *push_uninitialized_struct(context->arena, u8) = '"';
            }
            
            while(true){
                struct token *token = next_token_define(context);
                
                if(token->type == TOKEN_comma){
                    
                    if(paren_depth == 1){
                        if(arg->next){
                            argument_token_arrays[arg->argument_index].data   = array;
                            argument_token_arrays[arg->argument_index].amount = amount;
                            
                            if(arg->stringify_index != -1){
                                *push_uninitialized_struct(context->arena, u8) = '"';
                                stringified_arguments[arg->stringify_index] = create_string(argument_stringified_start, arena_current(context->arena) - argument_stringified_start);
                                
                                argument_stringified_start = arena_current(context->arena);
                                *push_uninitialized_struct(context->arena, u8) = '"';
                            }
                            
                            //
                            // Reinitialize the whitespace tracker and delete the leading whitespace of the next argument
                            //
                            eat_whitespace_comments_and_newlines_define(context);
                            last_was_whitespace = null;
                            
                            array  = array + amount;
                            amount = 0;
                            
                            arg = arg->next;
                            continue;
                        }else if(define->is_varargs){
                            // just collect all the arguments into the __VA_ARGS__ argument.
                        }else{
                            begin_error_report(context);
                            report_error(context, token_to_expand, "Too many arguments in function-like macro invocation.");
                            report_error(context, define->defined_token, "... Here is the definition of the macro.");
                            end_error_report(context);
                            return null;
                        }
                    }
                    
                }else if(token->type == TOKEN_open_paren){
                    paren_depth += 1;
                }else if(token->type == TOKEN_closed_paren){
                    paren_depth -= 1;
                    
                    if(paren_depth == 0){
                        argument_token_arrays[arg->argument_index].data   = array;
                        argument_token_arrays[arg->argument_index].amount = amount;
                        
                        if(arg->stringify_index != -1){
                            *push_uninitialized_struct(context->arena, u8) = '"';
                            stringified_arguments[arg->stringify_index] = create_string(argument_stringified_start, arena_current(context->arena) - argument_stringified_start);
                        }
                        
                        if(arg->next){
                            if(define->is_varargs && !arg->next->next){
                                // varargs with no arguments in __VA_ARGS__ is fine
                                argument_token_arrays[arg->next->argument_index] = (struct token_array)zero_struct;
                                break;
                            }
                            
                            begin_error_report(context);
                            report_error(context, token_to_expand, "Too few arguments in function-like macro invocation.");
                            report_error(context, define->defined_token, "... Here is the definition of the macro.");
                            end_error_report(context);
                            return null;
                        }else{
                            break;
                        }
                    }
                }else if(token->type == TOKEN_invalid){
                    report_error(context, token_to_expand, "Expected a ')' while collecting arguments for macro expansion.");
                    return null;
                }
                
                if(arg->stringify_index != -1){
                    
                    if(!(token->type == TOKEN_whitespace || token->type == TOKEN_newline)){
                        //
                        // If we encounter a non-whitespace token but we had a whitespace token, emit a whitespace
                        //
                        if(last_was_whitespace){
                            *push_uninitialized_struct(context->arena, u8) = ' ';
                        }
                    }
                    
                    switch(token->type){
                        
                        // these are handled above
                        case TOKEN_whitespace: case TOKEN_newline: break;
                        
                        case TOKEN_character_literal:
                        case TOKEN_string_literal:{
                            struct string string = token_get_string(token);
                            
                            smm size = 0;
                            for(smm i = 0; i < string.size; i++){
                                if(string.data[i] == '\''){
                                    size += 2;
                                }else if(string.data[i] == '"'){
                                    size += 2;
                                }else if(string.data[i] == '\\'){
                                    size += 2;
                                }else{
                                    size += 1;
                                }
                            }
                            
                            u8 *data = push_uninitialized_data(context->arena, u8, size);
                            
                            smm at = 0;
                            for(smm i = 0; i < string.size; i++){
                                if(string.data[i] == '\''){
                                    data[at++] = '\\';
                                    data[at++] = '\'';
                                }else if(string.data[i] == '"'){
                                    data[at++] = '\\';
                                    data[at++] = '"';
                                }else if(string.data[i] == '\\'){
                                    data[at++] = '\\';
                                    data[at++] = '\\';
                                }else{
                                    data[at++] = string.data[i];
                                }
                            }
                            
                            assert(at == size);
                        }break;
                        default:{
                            push_string_copy(context->arena, token_get_string(token));
                        }break;
                    }
                }
                
                
                if(token->type == TOKEN_whitespace || token->type == TOKEN_newline){
                    last_was_whitespace = token;
                    continue;
                }else if(last_was_whitespace){
                    amount++;
                    
                    struct token *whitespace_token = push_uninitialized_struct(&context->scratch, struct token);
                    *whitespace_token = *last_was_whitespace;
                    whitespace_token->type = TOKEN_whitespace;
                    
                    last_was_whitespace = null;
                }
                
                amount++;
                *push_uninitialized_struct(&context->scratch, struct token) = *token;
            }
        }
        
        {
            //
            // Expand the 'argument_token_array' to 'expanded_argument_token_arrays'
            //
            
            // save the tokenizer state so we can expand the arguments in isolation
            
            smm saved_token_stack_blocked_size = context->token_stack.blocked_size;
            context->token_stack.blocked_size = context->token_stack.size;
            
            //
            // expand the arguments of the define.
            //
            for(struct define_argument *arg = define->arguments.first; arg; arg = arg->next){
                assert(arg->argument_index < define->arguments.count);
                
                // if we don't need the expanded version don't expand
                if(arg->needs_to_be_expanded_count == 0) continue; 
                
                if(argument_token_arrays[arg->argument_index].amount){
                    
                    push_to_token_stack(context, argument_token_arrays[arg->argument_index], 0, null);
                    
                    //
                    // @note: these cannot be daisy chained, as there is a recursive call
                    // 
                    
                    smm amount   = 0;
                    smm capacity = 8;
                    struct token *array = push_uninitialized_data(&context->scratch, struct token, capacity);
                    
                    while(true){
                        struct token *token = next_token_define(context);
                        if(token->type == TOKEN_invalid) break;
                        
                        if(token->type == TOKEN_identifier){
                            struct define_node *define_in_argument = lookup_define(context, token->atom);
                            if(define_in_argument){
                                
                                int skip = 0;
                                
                                if(define_in_argument->is_function_like){
                                    eat_whitespace_comments_and_newlines_define(context); 
                                    if(!peek_token_define(context, TOKEN_open_paren)){
                                        skip = 1;
                                    }
                                }
                                
                                if(!skip){
                                    if(define_in_argument->is_disabled){
                                        dynarray_maybe_grow(struct token, &context->scratch, array, amount, capacity);
                                        
                                        // We have to prevent this identifier from being expanded again, after the define might be reenabled.
                                        // For example:
                                        // 
                                        //     #define member a.member
                                        //     #define def(m) m
                                        //     def(member);
                                        //     
                                        // def(member) -> expand(a.member) -> a.member
                                        // 
                                        // This is because of the following passage from the c-spec:
                                        // 
                                        // "Furthermore, if any nested replacements encounter the name of the macro being replaced,
                                        //  it is not replaced. These nonreplaced macro name preprocessing tokens are no longer
                                        //  available for further replacement even if they are later (re)examined in contexts in which
                                        //  that macro name preprocessing token would otherwise have been replaced.
                                        // 
                                        // We implement this by making these tokens not identifiers anymore.
                                        // 
                                        struct token *new_token = &array[amount++];
                                        *new_token = *token;
                                        new_token->type = TOKEN_identifier_dont_expand_because_it_comes_from_a_fully_expanded_macro;
                                        continue;
                                    }else{
                                        token = expand_define(context, token, define_in_argument, macro_expansion_record);
                                        if(!token) continue; 
                                    }
                                } 
                            }
                        }
                        
                        if(token->type == TOKEN_invalid) break;
                        
                        dynarray_maybe_grow(struct token, &context->scratch, array, amount, capacity);
                        array[amount++] = *token;
                    }
                    
                    expanded_argument_tokens[arg->argument_index].data   = array;
                    expanded_argument_tokens[arg->argument_index].amount = amount;
                }else{
                    // if there are no tokens in the argument, the expanded argument is empty
                    expanded_argument_tokens[arg->argument_index] = (struct token_array)zero_struct;
                }
            }
            
            // reset the tokenizer state
            context->token_stack.blocked_size = saved_token_stack_blocked_size;
        }
    }
    
    skip_define_argument_parsing_because_the_define_has_no_arguments:;
    skip_define_argument_parsing_because_the_define_has_no_replacement_list:;
    
    smm define_token_stack_start = context->token_stack.size;
    smm define_token_stack_count = define->token_stack_node_count;
    
    if(context->token_stack.size + define_token_stack_count > context->token_stack.capacity){
        smm new_capacity = max_of(2 * context->token_stack.capacity, context->token_stack.size + define_token_stack_count);
        struct token_stack_node *new_nodes = push_uninitialized_data(&context->scratch, struct token_stack_node, new_capacity);
        memcpy(new_nodes, context->token_stack.nodes, sizeof(*new_nodes) * context->token_stack.capacity);
        context->token_stack.nodes = new_nodes;
        context->token_stack.capacity = new_capacity;
    }
    context->token_stack.size += define_token_stack_count;
    
    struct token_stack_node *define_token_stack_at = context->token_stack.nodes + (define_token_stack_start + define_token_stack_count - 1);
    
    for(struct define_replacement_node *replacement = define->replacement_list.first; replacement; replacement = replacement->next){
        
        // @note: we copy all (relevant) tokens outside the tokenizer, thus all allocations can be on 'scratch'
        switch(replacement->kind){
            case DEFINE_REPLACEMENT_tokens:{
                define_token_stack_at->tokens = replacement->tokens;
                define_token_stack_at->at = 0;
                define_token_stack_at->define_to_reenable_on_exit = 0;
                define_token_stack_at -= 1;
            }break;
            case DEFINE_REPLACEMENT_argument:{
                define_token_stack_at->tokens = expanded_argument_tokens[replacement->argument_index];
                define_token_stack_at->at = 0;
                define_token_stack_at->define_to_reenable_on_exit = 0;
                define_token_stack_at -= 1;
            }break;
            case DEFINE_REPLACEMENT_hash:{
                struct token *string_token = push_uninitialized_struct(&context->scratch, struct token);
                string_token->type   = TOKEN_string_literal;
                
                string_token->location_index = macro_expansion_record->macro_expansion_index;
                
                assert(replacement->stringify_index != -1);
                string_token->data = stringified_arguments[replacement->stringify_index].data;
                string_token->size = (u32)stringified_arguments[replacement->stringify_index].size;                
                string_token->string_hash = 0;
                
                struct token_array token_array = {.data = string_token, .size = 1};
                define_token_stack_at->tokens = token_array;
                define_token_stack_at->at = 0;
                define_token_stack_at->define_to_reenable_on_exit = 0;
                define_token_stack_at -= 1;
            }break;
            case DEFINE_REPLACEMENT_hashhash:{
                
                b32 prefix_is_empty  = false;
                b32 postfix_is_empty = false;
                
                struct token *prefix_token  = null;
                struct token *postfix_token = null;
                
                if(replacement->prefix_argument != -1){
                    // @note: push the non expanded argument
                    struct token_array arg_tokens = argument_token_arrays[replacement->prefix_argument];
                    
                    if(arg_tokens.amount == 0){
                        prefix_is_empty = true;
                    }else if(arg_tokens.amount == 1){
                        prefix_token = arg_tokens.data;
                    }else{
                        struct token_array token_array = {.data = arg_tokens.data, .size = arg_tokens.amount - 1};
                        define_token_stack_at->tokens = token_array;
                        define_token_stack_at->at = 0;
                        define_token_stack_at->define_to_reenable_on_exit = 0;
                        define_token_stack_at -= 1;
                        
                        prefix_token = arg_tokens.data + arg_tokens.amount - 1;
                    }
                }else{
                    // :cannot_store_prefix
                    // we cannot predict the prefix token while parsing defines, as there can be ## chains and
                    // thus we have to lookup the _prefix_token_ here, from the previous tokens.
                    
                    while(true){
                        assert(context->token_stack.size > (define_token_stack_at + 1) - context->token_stack.nodes);
                        struct token_stack_node *last = define_token_stack_at + 1;
                        
                        for(smm i = last->tokens.amount - 1; i >= 0; i--){
                            struct token *token = last->tokens.data + i;
                            if(token->type == TOKEN_whitespace || token->type == TOKEN_newline){
                                continue;
                            }
                            
                            // delete all the tokens until (and including) a relevant one
                            prefix_token = token;
                            last->tokens.amount = i;
                            break;
                        }
                        
                        if(prefix_token) break;
                        
                        define_token_stack_at += 1;
                    }
                }
                
                struct token_array postfix_array = zero_struct;
                
                if(replacement->postfix_argument != -1){
                    struct token_array arg_tokens = argument_token_arrays[replacement->postfix_argument];
                    
                    if(arg_tokens.amount == 0){
                        postfix_is_empty = true;
                    }else if(arg_tokens.amount == 1){
                        postfix_token = arg_tokens.data;
                    }else{
                        postfix_token = arg_tokens.data;
                        
                        postfix_array.data   = arg_tokens.data   + 1;
                        postfix_array.amount = arg_tokens.amount - 1;
                    }
                }else{
                    postfix_token = replacement->postfix_token;
                }
                
                
                // @note: GCC extension for ', ##  __VA_ARGS__'. And I allow this for any macro.
                if(postfix_is_empty && !prefix_is_empty && prefix_token->type == TOKEN_comma) break;
                
                struct string prev_string = prefix_is_empty  ? string("") : token_get_string(prefix_token);
                struct string next_string = postfix_is_empty ? string("") : token_get_string(postfix_token);
                
                // @leak: this needs to be allocated in 'context->arena' as the resulting tokens
                //        need to point to something valid
                struct string concat = string_concatenate(context->arena, prev_string, next_string);
                
                struct raw_token_array raw_tokens = tokenize_raw(context, concat);
                
                struct token_array tokens = {
                    .data = push_uninitialized_data(context->arena, struct token, raw_tokens.size),
                    .size = raw_tokens.size,
                };
                
                for(smm index = 0, offset = 0; index < raw_tokens.size; offset += raw_tokens.data[index].size, index++){
                    tokens.data[index].type = raw_tokens.data[index].type;
                    tokens.data[index].location_index = macro_expansion_record->macro_expansion_index;
                    tokens.data[index].data = concat.data + offset;
                    tokens.data[index].size = raw_tokens.data[index].size;
                    
                    if(tokens.data[index].type == TOKEN_identifier){
                        tokens.data[index].string_hash = (u32)atom_hash(token_get_string(&tokens.data[index]));
                    }
                }
                
                if(tokens.amount){
                    // @note: amount can be 0 for 
                    //            #define C(a,b) a##b
                    //            C(,)
                    define_token_stack_at->tokens = tokens;
                    define_token_stack_at->at = 0;
                    define_token_stack_at->define_to_reenable_on_exit = 0;
                    define_token_stack_at -= 1;
                }
                
                if(postfix_array.data){
                    define_token_stack_at->tokens = postfix_array;
                    define_token_stack_at->at = 0;
                    define_token_stack_at->define_to_reenable_on_exit = 0;
                    define_token_stack_at -= 1;
                }
            }break;
            invalid_default_case();
        }
    }
    
    while(define_token_stack_at >= context->token_stack.nodes + define_token_stack_start){
        define_token_stack_at->tokens.size = 0;
        define_token_stack_at->at = 0;
        define_token_stack_at->define_to_reenable_on_exit = 0;
        define_token_stack_at -= 1;
    }
    
    // 
    // Rescanning
    // 
    
    // "After all parameters in the replacement list have been substituted [...]. 
    //  The resulting token sequence is rescanned along with all subsequent preprocessing
    //  tokens of the source file, for more macro names to replace."
    
    if(define_token_stack_count){
        
        // Disable the define during the rescan.
        // 
        // "If the name of the macro being replaced is found during this scan of the replacement list
        //  (not including the rest of the source file's preprocessing tokens), it is not replaced.
        //  Furthermore, if any nested replacements encounter the name of the macro being replaced,
        //  it is not replaced."
        //  
        
        define->is_disabled = true;
        
        context->token_stack.nodes[define_token_stack_start].define_to_reenable_on_exit = define;
    }
    
    return null;
}

//_____________________________________________________________________________________________________________________
// *_token routines

func b32 in_current_token_array(struct context *context){
    return (context->token_at < context->tokens.size);
}

func void begin_token_array(struct context *context, struct token_array array){
    assert(array.amount != 0);
    
    context->tokens = array;
    context->token_at = 0;
}

func struct token *get_current_token(struct context *context){
    if(context->token_at < 0 || context->token_at >= context->tokens.amount) return &globals.invalid_token;
    return context->tokens.data + context->token_at;
}

func struct token *next_token(struct context *context){
    struct token *ret = get_current_token(context);
    // :token_at_overshoot
    context->token_at++;
    return ret;
}

func struct token *prev_token(struct context *context){
    // :token_at_overshoot
    context->token_at--;
    return get_current_token(context);
}

func struct token *expect_token(struct context *context, enum token_type type, char *error){
    struct token *token = get_current_token(context);
    if(token->type != type){
        struct token *site = get_current_token_for_error_report(context);
        report_syntax_error(context, site, error);
        return token;
    }
    
    // :token_at_overshoot
    context->token_at++;
    return token;
}

func struct token *peek_token(struct context *context, enum token_type type){
    struct token *token = get_current_token(context);
    if(token->type == type){
        return token;
    }
    return null;
}

func struct token *peek_token_eat(struct context *context, enum token_type type){
    struct token *token = get_current_token(context);
    if(token->type == type){
        // :token_at_overshoot
        context->token_at++;
        return token;
    }
    return null;
}

//_____________________________________________________________________________________________________________________
// Include string processing.

// Used by both include parsing and __has_include.
struct string parse_include_string_after_it_has_been_preprocessed(struct context *context, struct token *site, int *is_system_include){
    struct string file_name = zero_struct;
    
    if(peek_token(context, TOKEN_string_literal)){
        *is_system_include = false;
        
        file_name = strip_prefix_and_quotes(token_get_string(next_token(context)));
    }else if(peek_token(context, TOKEN_smaller)){
        *is_system_include = true;
        
        struct token *smaller = next_token(context);
        
        struct string_list include_string = zero_struct;
        
        while(!peek_token(context, TOKEN_bigger) && !peek_token(context, TOKEN_invalid)){
            struct string token_string = push_token_string(context, next_token(context), true);
            string_list_postfix(&include_string, &context->scratch, token_string);
        }
        
        if(peek_token(context, TOKEN_invalid)){
            report_error(context, smaller, "Newline in <>-include.");
            return file_name;
        }
        
        struct token *bigger = next_token(context);
        
        file_name = string_list_flatten(include_string, &context->scratch);
        
        assert(smaller->type == TOKEN_smaller && smaller->data);
        assert(bigger->type  == TOKEN_bigger  && bigger->data);
        
    }else{
        report_error(context, site, "Expected either \"\"-include or <>-include.");
    }
    return file_name;
}

func struct file *load_or_get_source_file_by_absolute_path(struct context *context, char *absolute_file_path, smm file_size, int is_system_include){
    
    smm file_name_hash = string_djb2_hash(string_from_cstring(absolute_file_path));
    
    struct temporary_memory temp = begin_temporary_memory(context->arena); // @cleanup: Is this really what we want to do?
    
    struct file *file = push_uninitialized_struct(context->arena, struct file); // @note: No need to zero, 'arena' never has any non-zero bytes.
    file->absolute_file_path = absolute_file_path;
    file->is_system_include  = is_system_include;
    atomic_store(int, file->in_progress, true);
    
    for(s32 table_index = 0; table_index < array_count(globals.file_table.data); table_index++){
        s32 index = (table_index + file_name_hash) & (array_count(globals.file_table.data) - 1);
        
        struct file *other = globals.file_table.data[index];
        
        if(!other){
            if(atomic_compare_and_swap(&globals.file_table.data[index], file, null) == null){
                // 
                // We are the ones who inserted this file!
                // So load it from the disk.
                // 
                file->file_index = index;
                smm size = atomic_postincrement(&globals.file_table.size);
                (void)size;
                // @cleanup report error on too many includes?
                
                solidify_temporary_memory(temp);
                break;
            }
            other = globals.file_table.data[index];
            assert(other);
        }
        
        if(cstring_match(absolute_file_path, other->absolute_file_path)){
            
            // Wait for the file to be done.
            while(atomic_load(smm, other->in_progress) == true) _mm_pause();
            
            memset(file, 0, sizeof(*file));
            end_temporary_memory(temp);
            return other;
        }
    }
    
    begin_counter(context, load_file);
    
    // :padded_file_size
    // 
    // @WARNING: We have to add 128 padding bytes as we are using 'hash_md5_inplace' in coff_writer.c
    // 
    smm pad_size = 128;
    smm padded_file_size;
    u8 *file_buffer;
    
    struct os_file os_file;
    if(absolute_file_path[0] == '-' && absolute_file_path[1] == 0){
        os_file = os_read_stdin();
        if(os_file.file_does_not_exist){
            report_error(context, 0, "Error: Could not read from stdin.");
            goto end;
        }
        
        file_size = os_file.size;
        padded_file_size = file_size + pad_size;
        file_buffer = os_file.data;
    }else{
#ifndef _WIN32
        // On linux file_size might not be set yet, because the file iterator does not set it...
#ifdef FUZZING
        if(!file_size) file_size = os_load_file_fuzzing(absolute_file_path, 0, 0).size;
#else
        if(!file_size) file_size = os_load_file(absolute_file_path, 0, 0).size;
#endif
#endif
        
        padded_file_size = file_size + pad_size;
        file_buffer = push_uninitialized_data(context->arena, u8, padded_file_size);
        
#ifdef FUZZING
        os_file = os_load_file_fuzzing(absolute_file_path, file_buffer, padded_file_size);
#else
        os_file = os_load_file(absolute_file_path, file_buffer, padded_file_size);
#endif
    }
    // 
    // Clear the added padding, this will *really* zero-terminate the file.
    // 
    // memset(buf + file_size, 0, pad_size); 
    // 
    // @note: We do not have to clear the padding, as we never deallocate from 'arena'.
    // 
    
    end_counter(context, load_file);
    
    if(os_file.amount != file_size){
        report_error(context, 0, "Error: File '%s' changed during compilation.", absolute_file_path);
        goto end;
    }
    
    file->os_file = os_file;
    file->amount_of_times_included = 0;
    
    // :newline_at_the_end_of_the_file
    // 
    // Put a newline at the very end of the file, this makes sure directives do not have to 
    // worry about end of file.
    // Put another newline there, so we don't have to worry about backslashes ruining our fun.
    file_buffer[file_size] = '\n';
    file_buffer[file_size + 1] = '\n';
    file_buffer[file_size + 2] = '\n'; // e.g: "\
    
    struct string file_contents = {
        .data = os_file.data,
        .size = os_file.size + 3,
    };
    
    // 
    // BOM (Byte Order Mark) handling.
    // 
    if(file_buffer[0] == 0xEF && file_buffer[1] == 0xBB && file_buffer[2] == 0xBF){
        // UTF8-BOM
        file_contents.data += 3;
        file_contents.size -= 3;
    }else if((file_buffer[0] == 0xEF && file_buffer[1] == 0xFF) || (file_buffer[0] == 0xFF && file_buffer[1] == 0xFE)){
        // Big Endian UTF16
        report_error(context, 0, "Error: File '%s' starts with a UTF-16 Byte Order Mark. UTF-16 source files are not supported at this point.", absolute_file_path);
        goto end;
    }
    
    file->contents = file_contents;
    file->tokens = tokenize_raw(context, file_contents);
    
    end:
    atomic_store(int, file->in_progress, false);
    
    return file;
}

// If the last include is null, this is called as a last resort in `get_or_load_file_for_include_string` otherwise it is called from #include_next.
func struct file *get_or_load_file_by_walking_system_include_directories(struct context *context, struct string include_string, struct file *include_next){
    
    int found_last = (include_next == null); 
    
    for(struct string_list_node *node = globals.system_include_directories.list.first; node; node = node->next){
        
        struct string directory = node->string;
        
        if(!found_last){
            // 
            // Check if 'include_next->absolute_file_path' starts with 'node->string'.
            // 
            char *include_next_file_path = include_next->absolute_file_path;
            
            int skip = false;
            
            for(smm index = 0; index < directory.size && include_next_file_path[index]; index++){
                if(directory.data[index] != include_next_file_path[index]){
                    skip = true;
                    break;
                }
            }
            
            if(!skip) found_last = true;
            continue;
        }
        
        struct string path = concatenate_file_paths(&context->scratch, directory, include_string);
        struct os_file dummy = os_load_file((char *)path.data, 0, 0);
        if(!dummy.file_does_not_exist){
            return load_or_get_source_file_by_absolute_path(context, push_cstring_from_string(context->arena, path), dummy.size, /*is_system_include*/1);
        }
    }
    
    return null;
}

func struct file *get_or_load_file_for_include_string(struct context *context, struct token *directive, struct string include_string, int is_system_include){
    
    include_string = push_zero_terminated_string_copy(context->arena, include_string);
    
#if _WIN32
    hacky_canonicalize_file_for_case_insensitivity(&include_string);
#endif
    
    struct file *file = null;
    
    if(!is_system_include){
        
        //
        // First check relative to this file.
        //
        struct file *parent_file = globals.file_table.data[token_get_file_index(context->current_compilation_unit, directive)];
        
        // For the purposes of reporting warnings we want to treat ""-includes in system include files the same as system includes.
        if(parent_file->is_system_include) is_system_include = true;
        
        struct string path = strip_file_name(string_from_cstring(parent_file->absolute_file_path));
        struct string absolute_file_path = canonicalize_slashes(concatenate_file_paths(&context->scratch, path, include_string));
        struct os_file dummy = os_load_file((char *)absolute_file_path.data, 0, 0);
        if(!dummy.file_does_not_exist){
            // 
            // The include was a relative ""-include.
            // 
            
            file = load_or_get_source_file_by_absolute_path(context, push_cstring_from_string(context->arena, absolute_file_path), dummy.size, is_system_include);
        }else{
            report_warning(context, WARNING_relative_include_is_treated_as_system_include, directive, "This \"\"-Include was not found relative to the source file \"%s\" and is therefore treated as a <>-Include. Include string is \"%.*s\".", parent_file->absolute_file_path, include_string.size, include_string.data);
        }
    }
    
    if(!file){
        // 
        // This is either a <>-include, or it failed the relative lookup.
        // 
        
        smm capacity = globals.system_include_table.capacity;
        struct system_include_file_entry *entries = globals.system_include_table.entries;
        
        u64 hash = string_djb2_hash(include_string);
        
        struct system_include_file_entry *entry = null;
        
        for(smm table_index = 0; table_index < capacity; table_index++){
            smm index = (hash + table_index) & (capacity - 1);
            
            if(!entries[index].absolute_file_path) break;
            
            if(string_match(entries[index].include_string, include_string)){
                entry = &entries[index];
                break;
            }
        }
        
        if(!entry){
            // 
            // Weapon of last resort, try to look it up by walking the system_include_directories.
            // This has to be here for system includes that contain '..' in their path or '//' or something else non-cannonical.
            // 
            return get_or_load_file_by_walking_system_include_directories(context, include_string, /*include_next*/null);
        }
        
        
        if(entry->in_progress == 0){
            // 
            // The file is not yet loaded, try to load it.
            // 
            
            if(atomic_compare_and_swap_smm(&entry->in_progress, 1, 0) == 0){
                // 
                // We are the ones who are supposed to load the file.
                // 
                entry->file = load_or_get_source_file_by_absolute_path(context, entry->absolute_file_path, entry->file_size, is_system_include);
            }
        }
        
        // Wait for the file to be done.
        while(atomic_load(smm, entry->in_progress) == 1) _mm_pause();
        
        file = entry->file;
    }
    
    return file;
}


//_____________________________________________________________________________________________________________________
// static if evaluation

enum static_if_evaluate_operation{
    STATIC_IF_EVALUATE_none,
    
    STATIC_IF_EVALUATE_parenthesized_expression,
    STATIC_IF_EVALUATE_ternary_condition,
    STATIC_IF_EVALUATE_ternary_if_true,
    
    STATIC_IF_EVALUATE_logical_not,
    STATIC_IF_EVALUATE_bitwise_not,
    STATIC_IF_EVALUATE_unary_minus,
    
    STATIC_IF_EVALUATE_left_shift,
    STATIC_IF_EVALUATE_right_shift,
    
    STATIC_IF_EVALUATE_and,
    STATIC_IF_EVALUATE_or,
    STATIC_IF_EVALUATE_xor,
    
    STATIC_IF_EVALUATE_times,
    STATIC_IF_EVALUATE_div,
    STATIC_IF_EVALUATE_mod,
    
    STATIC_IF_EVALUATE_plus,
    STATIC_IF_EVALUATE_minus,
    
    STATIC_IF_EVALUATE_logical_equals,
    STATIC_IF_EVALUATE_logical_unequals,
    STATIC_IF_EVALUATE_logical_bigger_equals,
    STATIC_IF_EVALUATE_logical_smaller_equals,
    STATIC_IF_EVALUATE_logical_bigger,
    STATIC_IF_EVALUATE_logical_smaller,
    
    STATIC_IF_EVALUATE_logical_and,
    STATIC_IF_EVALUATE_logical_or,
    
    STATIC_IF_EVALUATE_operation_count,
};

struct static_if_evaluate_stack_node{
    enum static_if_evaluate_operation operation;
    int is_unsigned;
    u64 value;
    struct token *token;
    int should_skip_undefined_identifier;
};

func struct static_if_evaluate_stack_node *static_if_stack_current(struct context *context){
    assert(0 <= context->static_if_stack_at && context->static_if_stack_at < context->static_if_stack_capacity);
    return context->static_if_evaluate_stack + context->static_if_stack_at;
}

// @note: Technically returns an element out of bounds so be careful!
func struct static_if_evaluate_stack_node *static_if_stack_pop(struct context *context){
    struct static_if_evaluate_stack_node *ret = context->static_if_evaluate_stack + context->static_if_stack_at;
    if(context->static_if_stack_at > 0) context->static_if_stack_at -= 1;
    return ret;
}

func void static_if_stack_push(struct context *context, struct token *token, enum static_if_evaluate_operation operation, s64 value, int is_unsigned){
    
    dynarray_maybe_grow(struct static_if_evaluate_stack_node, context->arena, context->static_if_evaluate_stack, context->static_if_stack_at + 1, context->static_if_stack_capacity);
    
    // @note pre incremented
    struct static_if_evaluate_stack_node *node = context->static_if_evaluate_stack + ++context->static_if_stack_at;
    node->token     = token;
    node->operation = operation;
    node->is_unsigned = is_unsigned;
    node->value     = value;
    node->should_skip_undefined_identifier = context->static_if_evaluate_should_skip_undefined_identifier;
}

// directive is only here to report errors
func s64 static_if_evaluate(struct context *context){
    
    
    // prevent the usage of the *token_raw routines
    prevent_usage(peek_token_raw);
    prevent_usage(next_token_raw);
    prevent_usage(get_current_token_raw);    
    prevent_usage(peek_token_eat_raw);
    
    begin_counter(context, static_if_evaluate);
    context->static_if_evaluate_should_skip_undefined_identifier = false;
    context->static_if_stack_at = 0;
    
    retry:;
    if(context->error) return 0;
    
    // "[...], all signed integer types and all unsigned integer types act as if they have the same 
    //  representation as, respectively, the types intmax_t and uintmax_t defined in the header <stdint.h>."
    
    // 
    // I think this means that there are only two types 'intmax_t' and 'uintmax_t', cl, clang and gcc both print "Hello" here:
    // 
    //     #if (123u - 1245ll) > 0
    //          #error "Hello"
    //     #endif
    //     
    // Meaning (123u - 1245ll) = (123ull - 1234ll) > 0
    // 
    
    u64 value = 0;
    int is_unsigned = 0;
    
    struct token *test = next_token(context);
    
    switch(test->type){
        case TOKEN_logical_not: static_if_stack_push(context, test, STATIC_IF_EVALUATE_logical_not, 0, 0); goto retry;
        case TOKEN_bitwise_not: static_if_stack_push(context, test, STATIC_IF_EVALUATE_bitwise_not, 0, 0); goto retry;
        case TOKEN_minus:       static_if_stack_push(context, test, STATIC_IF_EVALUATE_unary_minus, 0, 0); goto retry;
        case TOKEN_plus:        /* just ignore this I guess */                                             goto retry;
        
        case TOKEN_character_literal:{
            struct parsed_integer parsed_integer = parse_character_literal(context, test);
            switch(parsed_integer.number_kind){
                case NUMBER_KIND_s8:  value = (s8)parsed_integer.value; break;
                case NUMBER_KIND_u16: value = (u16)parsed_integer.value; is_unsigned = 1; break;
                case NUMBER_KIND_u32: value = (u32)parsed_integer.value; is_unsigned = 1; break;
                case NUMBER_KIND_invalid:{
                    report_error(context, test, "Invalid prefix on string literal.");
                }break;
                invalid_default_case();
            }
        }break;
        
        case TOKEN_integer_literal:{
            struct parsed_integer parsed_integer = parse_integer_literal(context, test);
            
            value = parsed_integer.value;
            
            switch(parsed_integer.number_kind){
                
                // For 0xffffffff (hex u32_max):
                // 
                // Okay, As far as I undestand, all of these types (are!) just int64 so the first type that matches is s64. 
                // Hence, we don't have the case where we need to check for values between s32_max and u32_max.
                
                case NUMBER_KIND_int:
                case NUMBER_KIND_long:
                case NUMBER_KIND_long_long:{
                    if(value <= max_s64) break;
                    report_warning(context, WARNING_integer_literal_too_large_to_be_signed, test, "Integer literal exceeds the maximum value representable as a signed integer and is interpreted as unsigned.");
                    is_unsigned = 1;
                }break;
                
                case NUMBER_KIND_unsigned:
                case NUMBER_KIND_unsigned_long:
                case NUMBER_KIND_unsigned_long_long:{
                    is_unsigned = 1;
                }break;
                
                case NUMBER_KIND_s8:  value = (s8)value;  break;
                case NUMBER_KIND_s16: value = (s16)value; break;
                case NUMBER_KIND_s32: value = (s32)value; break;
                case NUMBER_KIND_s64: value = (s64)value; break;
                
                case NUMBER_KIND_u8:  value = (u8)value;  is_unsigned = 1; break;
                case NUMBER_KIND_u16: value = (u16)value; is_unsigned = 1; break;
                case NUMBER_KIND_u32: value = (u32)value; is_unsigned = 1; break;
                case NUMBER_KIND_u64: value = (u64)value; is_unsigned = 1; break;
                
                case NUMBER_KIND_float32:
                case NUMBER_KIND_float64:{
                    report_error(context, test, "Unexpected token in '#if' operand.");
                }break;
                
                default: break; // We have reported an error in `parse_*_literal`.
            }
        }break;
        
        case TOKEN_identifier:{
            if(string_match(token_get_string(test), string("defined"))){ // @cleanup: atoms match ?
                eat_whitespace_and_comments_define(context);
                struct token *got_paren = peek_token_eat(context, TOKEN_open_paren);
                
                eat_whitespace_and_comments_define(context);
                
                struct token *token = expect_token(context, TOKEN_identifier, "Expected an identifier after 'defined'.");
                
                if(got_paren) expect_token(context, TOKEN_closed_paren, "Expected a ')' after 'defined(<identifier>'.");
                
                if(context->should_exit_statement) return 0;
                
                value = lookup_define(context, token->atom) != null;
                is_unsigned = 0;
            }else if(string_match(token_get_string(test), string("__has_include"))){
                eat_whitespace_and_comments_define(context);
                struct token *got_paren = peek_token_eat(context, TOKEN_open_paren);
                
                eat_whitespace_and_comments_define(context);
                
                int is_system_include;
                struct string file_name = parse_include_string_after_it_has_been_preprocessed(context, test, &is_system_include);
                
                // @note: I assume that you will include the thing if you use __has_include on it... so we already load the thing here.
                struct file *file = get_or_load_file_for_include_string(context, test, file_name, is_system_include);
                
                value = (file != null);
                is_unsigned = 0;
                
                if(got_paren) expect_token(context, TOKEN_closed_paren, "Expected a ')' after '__has_include(<include-string>");
                
                if(context->should_exit_statement) return 0;
            }else if(string_match(token_get_string(test), string("__has_attribute"))){
                eat_whitespace_and_comments_define(context);
                struct token *got_paren = peek_token_eat(context, TOKEN_open_paren);
                
                eat_whitespace_and_comments_define(context);
                
                struct token *token = expect_token(context, TOKEN_identifier, "Expected an identifier after '__has_attribute'.");
                
                if(got_paren) expect_token(context, TOKEN_closed_paren, "Expected a ')' after '__has_attribute(<identifier>'.");
                
                if(context->should_exit_statement) return 0;
                
                int have_attribute = 0;
                for(struct atom *check = &globals.one_before_first_extended_attribute + 1; check < &globals.one_past_last_extended_attribute; check += 1){
                    if(atoms_match(*check, token->atom)){
                        have_attribute = 1;
                        break;
                    }
                }
                
                value = have_attribute;
                is_unsigned = 0;
            }else{
                if(!context->static_if_evaluate_should_skip_undefined_identifier){
                    report_warning(context, WARNING_undefined_static_if_operand, test, "Undefined identifier in '#if' operand gets evaluated to zero.");
                }
                
                value = 0;
                is_unsigned = 0;
            }
        }break;
        case TOKEN_open_paren:{
            static_if_stack_push(context, test, STATIC_IF_EVALUATE_parenthesized_expression, 0, 0);
            goto retry;
            
            resume_for_parenthesized_expression:;
            if(test->type != TOKEN_closed_paren){
                if(test->type == TOKEN_invalid) test = get_current_token_for_error_report(context);
                report_error(context, test, "Expected ')' in '#if' argument."); // :Error
                return 0;
            }
        }break;
        default:{
            if(test == &globals.invalid_token){
                report_error(context, get_current_token_for_error_report(context), "Unexpected end to '#if'.");
            }else{
                report_error(context, test, "Unexpected token in '#if' operand.");
            }
            return 0;
        }break;   
    }
    
    static enum precedence{
        PRECEDENCE_prefix         = 2,
        PRECEDENCE_multiplicative = 3,
        PRECEDENCE_additive       = 4,
        PRECEDENCE_shift          = 5,
        PRECEDENCE_relational     = 6,
        PRECEDENCE_equality       = 7,
        PRECEDENCE_bitwise_and    = 8,
        PRECEDENCE_bitwise_xor    = 9,
        PRECEDENCE_bitwise_or     = 10,
        PRECEDENCE_logical_and    = 11,
        PRECEDENCE_logical_or     = 12,
        PRECEDENCE_ternary        = 13,
        PRECEDENCE_assignment     = 14,
        PRECEDENCE_comma          = 15,
        PRECEDENCE_parenthesized_expression = 16,
    } token_to_precedence[TOKEN_count] = {
        [TOKEN_times] = PRECEDENCE_multiplicative, 
        [TOKEN_slash] = PRECEDENCE_multiplicative, 
        [TOKEN_mod]   = PRECEDENCE_multiplicative,
        
        [TOKEN_plus]  = PRECEDENCE_additive, 
        [TOKEN_minus] = PRECEDENCE_additive,
        
        [TOKEN_left_shift]  = PRECEDENCE_shift, 
        [TOKEN_right_shift] = PRECEDENCE_shift,
        
        [TOKEN_bigger_equals]  = PRECEDENCE_relational,
        [TOKEN_smaller_equals] = PRECEDENCE_relational,
        [TOKEN_bigger]         = PRECEDENCE_relational,
        [TOKEN_smaller]        = PRECEDENCE_relational,
        
        [TOKEN_logical_equals]   = PRECEDENCE_equality,
        [TOKEN_logical_unequals] = PRECEDENCE_equality,
        
        [TOKEN_and] = PRECEDENCE_bitwise_and,
        [TOKEN_xor] = PRECEDENCE_bitwise_xor,
        [TOKEN_or]  = PRECEDENCE_bitwise_or,
        [TOKEN_logical_and] = PRECEDENCE_logical_and,
        [TOKEN_logical_or]  = PRECEDENCE_logical_or,
        
        [TOKEN_question_mark] = PRECEDENCE_ternary,
        
        // [TOKEN_comma] = PRECEDENCE_comma, // ?
    };
    
    struct token *binary_expression = next_token(context);
    
    while(context->static_if_stack_at > 0){
        static enum precedence operation_to_precedence[STATIC_IF_EVALUATE_operation_count] = {
            [STATIC_IF_EVALUATE_bitwise_not] = PRECEDENCE_prefix,
            [STATIC_IF_EVALUATE_logical_not] = PRECEDENCE_prefix,
            [STATIC_IF_EVALUATE_unary_minus] = PRECEDENCE_prefix,
            
            [STATIC_IF_EVALUATE_times]  = PRECEDENCE_multiplicative,
            [STATIC_IF_EVALUATE_div] = PRECEDENCE_multiplicative,
            [STATIC_IF_EVALUATE_mod]    = PRECEDENCE_multiplicative,
            
            [STATIC_IF_EVALUATE_plus]  = PRECEDENCE_additive,
            [STATIC_IF_EVALUATE_minus] = PRECEDENCE_additive,
            
            [STATIC_IF_EVALUATE_left_shift]  = PRECEDENCE_shift,
            [STATIC_IF_EVALUATE_right_shift] = PRECEDENCE_shift,
            
            [STATIC_IF_EVALUATE_logical_bigger_equals]  = PRECEDENCE_relational,
            [STATIC_IF_EVALUATE_logical_smaller_equals] = PRECEDENCE_relational,
            [STATIC_IF_EVALUATE_logical_bigger]         = PRECEDENCE_relational,
            [STATIC_IF_EVALUATE_logical_smaller]        = PRECEDENCE_relational,
            
            [STATIC_IF_EVALUATE_logical_equals]   = PRECEDENCE_equality,
            [STATIC_IF_EVALUATE_logical_unequals] = PRECEDENCE_equality,
            
            [STATIC_IF_EVALUATE_and] = PRECEDENCE_bitwise_and,
            [STATIC_IF_EVALUATE_xor] = PRECEDENCE_bitwise_xor,
            [STATIC_IF_EVALUATE_or]  = PRECEDENCE_bitwise_or,
            
            [STATIC_IF_EVALUATE_logical_and] = PRECEDENCE_logical_and,
            [STATIC_IF_EVALUATE_logical_or]  = PRECEDENCE_logical_or,
            
            [STATIC_IF_EVALUATE_parenthesized_expression] = PRECEDENCE_parenthesized_expression,
            
            
            // ternary:
            //     <expr> ? <parenthesized> : <ternary>
            [STATIC_IF_EVALUATE_ternary_condition] = PRECEDENCE_parenthesized_expression,
            [STATIC_IF_EVALUATE_ternary_if_true] = PRECEDENCE_ternary, // right-to-left associative
            // [STATIC_IF_EVALUATE_comma_expression] = PRECEDENCE_comma,
        };
        
        struct static_if_evaluate_stack_node *current = static_if_stack_current(context);
        
        enum precedence operation_precedence = operation_to_precedence[current->operation];
        enum precedence token_precedence     = token_to_precedence[binary_expression->type];
        
        if(token_precedence && operation_precedence > token_precedence) break;
        
        // Ternaries are right associative.
        if(operation_precedence == token_precedence && operation_precedence == PRECEDENCE_ternary) break;
        
        static_if_stack_pop(context);
        
        switch(current->operation){
            case STATIC_IF_EVALUATE_logical_not: value = !value; break;
            case STATIC_IF_EVALUATE_bitwise_not: value = ~value; break;
            case STATIC_IF_EVALUATE_unary_minus: value =  0 - (s64)value; break; // @cleanup: warning?
            
            case STATIC_IF_EVALUATE_left_shift:{
                is_unsigned |= current->is_unsigned;
                value = is_unsigned ? ((u64)current->value << (u64)(value & 63)) : ((s64)current->value << (s64)(value  & 63));
            }break;
            case STATIC_IF_EVALUATE_right_shift:{
                is_unsigned |= current->is_unsigned;
                value = is_unsigned ? ((u64)current->value >> (u64)(value & 63)) : ((s64)current->value >> (s64)(value & 63));
            }break;
            
            case STATIC_IF_EVALUATE_and: is_unsigned |= current->is_unsigned; value = current->value & value; break;
            case STATIC_IF_EVALUATE_or:  is_unsigned |= current->is_unsigned; value = current->value | value; break;
            case STATIC_IF_EVALUATE_xor: is_unsigned |= current->is_unsigned; value = current->value ^ value; break;
            
            case STATIC_IF_EVALUATE_times:{
                is_unsigned |= current->is_unsigned;
                value = is_unsigned ? ((u64)current->value * (u64)value) : ((s64)current->value * (s64)value);
            }break;
            
            case STATIC_IF_EVALUATE_div:{
                is_unsigned |= current->is_unsigned;
                if(value == 0){
                    report_error(context, get_current_token_for_error_report(context), "Divide by zero."); // @cleanup: More context if identifier was undefined.
                    return 0;
                }
                if(!is_unsigned && current->value == s64_min && value == -1){
                    report_error(context, get_current_token_for_error_report(context), "Invalid signed divide 'LLONG_MIN/(-1)'.");
                    return 0;
                }
                value = is_unsigned ? ((u64)current->value / (u64)value) : ((s64)current->value / (s64)value);
            }break;
            
            case STATIC_IF_EVALUATE_mod:{
                is_unsigned |= current->is_unsigned;
                if(value == 0){
                    report_error(context, get_current_token_for_error_report(context), "Mod with zero."); // @cleanup: More context if identifier was undefined.
                    return 0;
                }
                if(!is_unsigned && current->value == s64_min && value == -1){
                    report_error(context, get_current_token_for_error_report(context), "Invalid signed modulo 'LLONG_MIN%%(-1)'.");
                    return 0;
                }
                value = is_unsigned ? ((u64)current->value % (u64)value) : ((s64)current->value % (s64)value);
            }break;
            
            case STATIC_IF_EVALUATE_plus:  is_unsigned |= current->is_unsigned; value = current->value + value; break;
            case STATIC_IF_EVALUATE_minus: is_unsigned |= current->is_unsigned; value = current->value - value; break;
            
            case STATIC_IF_EVALUATE_logical_equals:   is_unsigned = 0; value = (current->value == value); break;
            case STATIC_IF_EVALUATE_logical_unequals: is_unsigned = 0; value = (current->value != value); break;
            
            case STATIC_IF_EVALUATE_logical_bigger_equals:{
                value = (is_unsigned | current->is_unsigned) ? ((u64)current->value >= (u64)value) : ((s64)current->value >= (s64)value);
                is_unsigned = 0;
            }break;
            
            case STATIC_IF_EVALUATE_logical_smaller_equals:{
                value = (is_unsigned | current->is_unsigned) ? ((u64)current->value <= (u64)value) : ((s64)current->value <= (s64)value);
                is_unsigned = 0;
            }break;
            
            case STATIC_IF_EVALUATE_logical_bigger:{
                value = (is_unsigned | current->is_unsigned) ? ((u64)current->value > (u64)value) : ((s64)current->value > (s64)value);
                is_unsigned = 0;
            }break;
            case STATIC_IF_EVALUATE_logical_smaller:{
                value = (is_unsigned | current->is_unsigned) ? ((u64)current->value < (u64)value) : ((s64)current->value < (s64)value);
                is_unsigned = 0;
            }break;
            
            case STATIC_IF_EVALUATE_logical_and:{
                is_unsigned = 0; 
                value = (current->value && value); 
                
                // Restore the old value of 'should_skip_undefined_identifier'.
                context->static_if_evaluate_should_skip_undefined_identifier = current->should_skip_undefined_identifier;
            }break;
                
            case STATIC_IF_EVALUATE_logical_or:{
                is_unsigned = 0; 
                value = (current->value || value); 
                
                // Restore the old value of 'should_skip_undefined_identifier'.
                context->static_if_evaluate_should_skip_undefined_identifier = current->should_skip_undefined_identifier;
            }break;
            
            case STATIC_IF_EVALUATE_parenthesized_expression:{
                // @note: leave 'value' where it is!
                test = binary_expression;
                goto resume_for_parenthesized_expression;
            }break;
            
            case STATIC_IF_EVALUATE_ternary_condition:{
                
                if(binary_expression->type != TOKEN_colon){
                    if(binary_expression == &globals.invalid_token){
                        report_error(context, get_current_token_for_error_report(context), "Unexpected end in '#if' after '?' operator. Expected ':'.");
                        
                    }else{
                        report_error(context, binary_expression, "Expected a ':'.");
                    }
                    return 0;
                }
                
                static_if_stack_push(context, current->token, STATIC_IF_EVALUATE_ternary_condition, current->value, current->is_unsigned);
                static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_ternary_if_true, value, is_unsigned);
                goto retry;
            }break;
            
            case STATIC_IF_EVALUATE_ternary_if_true:{
                struct static_if_evaluate_stack_node *if_true   = current;
                struct static_if_evaluate_stack_node *condition = static_if_stack_pop(context);
                
                assert(if_true->operation == STATIC_IF_EVALUATE_ternary_if_true && condition->operation == STATIC_IF_EVALUATE_ternary_condition);
                
                value = condition->value ? if_true->value : value;
            }break;
            
            invalid_default_case();
        }
    }
    
    switch(binary_expression->type){
        case TOKEN_times:            static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_times,                  value, is_unsigned); goto retry;
        case TOKEN_slash:            static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_div,                    value, is_unsigned); goto retry;
        case TOKEN_mod:              static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_mod,                    value, is_unsigned); goto retry;
        case TOKEN_plus:             static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_plus,                   value, is_unsigned); goto retry;
        case TOKEN_minus:            static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_minus,                  value, is_unsigned); goto retry;
        case TOKEN_left_shift:       static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_left_shift,             value, is_unsigned); goto retry;
        case TOKEN_right_shift:      static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_right_shift,            value, is_unsigned); goto retry;
        case TOKEN_bigger_equals:    static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_logical_bigger_equals,  value, is_unsigned); goto retry;
        case TOKEN_smaller_equals:   static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_logical_smaller_equals, value, is_unsigned); goto retry;
        case TOKEN_logical_equals:   static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_logical_equals,         value, is_unsigned); goto retry;
        case TOKEN_logical_unequals: static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_logical_unequals,       value, is_unsigned); goto retry;
        case TOKEN_bigger:           static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_logical_bigger,         value, is_unsigned); goto retry;
        case TOKEN_smaller:          static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_logical_smaller,        value, is_unsigned); goto retry;
        case TOKEN_and:              static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_and,                    value, is_unsigned); goto retry;
        case TOKEN_or:               static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_or,                     value, is_unsigned); goto retry;
        case TOKEN_xor:              static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_xor,                    value, is_unsigned); goto retry;
        case TOKEN_logical_and:{
            static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_logical_and, value, is_unsigned); 
            
            // 
            // Don't report 'undefined identifier'-warnings within the rhs if the lhs was 0.
            // This prevents us from reporting an error for '#if defined(_MSC_VER) && _MSC_VER >= 1337'.
            // 
            context->static_if_evaluate_should_skip_undefined_identifier |= (value == 0);
            
            goto retry;
        }
        
        case TOKEN_logical_or:{
            static_if_stack_push(context, binary_expression, STATIC_IF_EVALUATE_logical_or, value, is_unsigned); 
            
            // 
            // Don't report 'undefined identifier'-warnings within the rhs if the lhs was not 0.
            // This prevents us from reporting an error for '#if !defined(_MSC_VER) || _MSC_VER < 1337'.
            // 
            context->static_if_evaluate_should_skip_undefined_identifier |= (value != 0);
            
            goto retry;
        }
        
        case TOKEN_question_mark: static_if_stack_push(context, test, STATIC_IF_EVALUATE_ternary_condition, value, is_unsigned); goto retry;
        
        default: prev_token(context); break;
    }
    
    
    assert(context->static_if_stack_at == 0);
    end_counter(context, static_if_evaluate);
    
    return value;
}


//_____________________________________________________________________________________________________________________

func void maybe_push_file_to_include_stack(struct context *context, struct file *file, smm parent_include_file_index, u8 *site){
    
    //
    // Check if we are one of the files that contained a '#pragma once' in this compilation unit,
    // and if we do return no tokens.
    //
    b32 skip_include = false;
    for(struct pragma_once_list_node *once = context->pragma_once_file_list.first; once; once = once->next){
        if(once->file == file){
            // We don't have a file to report but we also don't have to load a file.
            skip_include = true;
            break;
        }
    }
    
    if(!skip_include){
        if(globals.cli_options.show_includes){
            print("Note: including file: %s\n", file->absolute_file_path);
        }
        
        //
        // Wait for the file to finish and return the stashed tokens.
        //
        struct raw_token_array tokens = file->tokens;
        
        atomic_preincrement(&file->amount_of_times_included);
        
        if(tokens.amount){
            push_to_include_stack(context, tokens, file, parent_include_file_index, site);
        }
    }
}

struct static_if_stack_node{
    struct static_if_stack_node *next;
    struct token *token;  // used to report an error if there was no matchin #endif (and for debugging)
    b32 is_disabled_elif; // used to handle '#if 1' -> '#elif 0' -> '#else' -> '#error asd' ->  '#endif'
    
    b32 is_true;
    b32 is_else;
};

// @note: if we left the tokens in a linked list of buckets, we would not have to copy them
func struct token_array file_tokenize_and_preprocess(struct context *context, struct string initial_absolute_file_path, smm file_size){
    
    context->counter_define_value = 0;
    
    if(globals.cli_options.show_includes){
        print("\n%.*s\n", initial_absolute_file_path.size, initial_absolute_file_path.data);
    }
    
    struct compilation_unit *current_compilation_unit = context->current_compilation_unit;
    
    struct file *main_file = load_or_get_source_file_by_absolute_path(context, (char *)initial_absolute_file_path.data, file_size, false);
    atomic_preincrement(&main_file->amount_of_times_included);
    current_compilation_unit->main_file = main_file;
    
    struct raw_token_array root_token_array = main_file->tokens;
    if(context->error || root_token_array.size == 0) return (struct token_array)zero_struct;
    
    // 
    // Initialize the token stack.
    // 
    context->token_stack.capacity = 0x100;
    context->token_stack.size = 0;
    context->token_stack.blocked_size = 0;
    context->token_stack.nodes = push_uninitialized_data(&context->scratch, struct token_stack_node, 0x100);
    
    // 
    // Initialize the include records.
    // 
    current_compilation_unit->include_records_capacity = 0x10;
    current_compilation_unit->include_records = push_data(context->arena, struct include_record, current_compilation_unit->include_records_capacity);
    current_compilation_unit->amount_of_include_records = 0;
    
    // 
    // Initialize the include stack.
    // 
    context->include_stack.capacity = 0x100;
    context->include_stack.size = 0;
    context->include_stack.nodes = push_uninitialized_data(&context->scratch, struct include_stack_node, 0x100);
    
    push_to_include_stack(context, root_token_array, main_file, -1, 0);
    
    // 
    // Push the predefined tokens as the first thing to be parsed!.
    // 
    push_to_include_stack(context, globals.predefined_tokens, globals.file_table.invalid_file, -1, 0);
    
    struct memory_arena *scratch = &context->scratch;
    
    struct token *emitted_token_buffer = push_uninitialized_data(&context->emit_arena, struct token, 0);
    
    struct{
        struct static_if_stack_node *first;  // top    of the stack
        struct static_if_stack_node *last;   // bottom of the stack
    } static_if_stack = zero_struct;
    
    b32 have_postponed_directive = false;
    struct postponed_directive{
        struct token *directive;
        struct token *saved_postponed_directive_base;
        enum preprocessor_directive directive_kind;
    } postponed_directive = zero_struct;
    
    b32 got_newline = true;
    int got_function_like_define_this_token = 0;
    struct define_node *got_function_like_define = 0;
    struct token define_token = {0};
    
    u64 macro_expansion_record_capacity = 0x10;
    current_compilation_unit->macro_expansion_records = push_data(context->arena, struct macro_expansion_record, macro_expansion_record_capacity);
    current_compilation_unit->amount_of_macro_expansion_records = 0;
    
    u64 define_parsing_stack_capacity = 0x10;
    u64 define_parsing_stack_size = 0;
    u64 define_parsing_paren_depth = 0;
    struct define_parsing_stack{
        struct define_node *define;
        u64 paren_depth;
        struct token *parameter_token_start;
    } *define_parsing_stack = push_data(context->arena, struct define_parsing_stack, define_parsing_stack_capacity);
    
    u64 define_parsing_stack_bottom = 0;
    
    while(1){
        
        while(1){
            jump_because_a_postponed_directive_was_executed:;
            
            struct include_stack_node *include_stack_node = &context->include_stack.nodes[context->include_stack.size-1];
            struct file *include_file = include_stack_node->file;
            struct raw_token_array tokens = include_stack_node->tokens;
            smm include_record_index = include_stack_node->include_record_index;
            
            smm offset = include_stack_node->offset;
            
            for(smm token_index = include_stack_node->at; token_index < tokens.size; offset += tokens.data[token_index].size, token_index++){
                
                struct raw_token *raw_token = &tokens.data[token_index];
                
                if(define_parsing_stack_size == define_parsing_stack_bottom && raw_token->type == TOKEN_whitespace) continue;
                
                if(raw_token->type == TOKEN_hash && got_newline){
                    include_stack_node->at = token_index + 1;
                    include_stack_node->offset = offset + raw_token->size;
                    got_function_like_define = 0;
                    got_function_like_define_this_token = 0;
                    
                    goto handle_directive;
                }
                
                struct define_node *define_to_expand = null;
                u32 raw_token_string_hash = 0;
                
                if(raw_token->type == TOKEN_identifier){
                    
                    struct atom raw_token_atom = atom_for_string(create_string(include_file->contents.data + offset, raw_token->size));
                    raw_token_string_hash = raw_token_atom.string_hash;
                    
                    if(define_parsing_stack_size == define_parsing_stack_bottom){
                        struct define_node *define = lookup_define(context, raw_token_atom);
                        
                        if(define){
                            assert(!define->is_disabled);
                            
                            if(context->in_static_if_condition && got_function_like_define && got_function_like_define->builtin_define_type == BUILTIN_DEFINE_defined){
                                // Don't expand the define.
                            }else{
                                define_token = (struct token){
                                    .type = TOKEN_identifier,
                                    .location_index = (s32)include_record_index,
                                    .atom = raw_token_atom,
                                };;
                                
                                if(define->is_function_like){
                                    got_function_like_define = define;
                                    got_function_like_define_this_token = 1;
                                }else{
                                    define_to_expand = define;
                                    goto skip_copy_out_for_object_like_define;
                                }
                            }
                        }
                    }
                }
                
                // 
                // Non-macro case
                // 
                
                if(raw_token->type == TOKEN_newline){
                    got_newline = true;
                    
                    if(have_postponed_directive){
                        //
                        // Handle the postponed directive!
                        // This can be either and '#include' or '#if' or '#elif'.
                        // The tokens for the directives are 
                        //     [current_directive->saved_emitted_token_count, emitted_tokens).
                        // Load these and then evaluate the directive.
                        //
                        struct token_array token_array = {
                            .data = postponed_directive.saved_postponed_directive_base,
                            .size = push_data(&context->emit_arena, struct token, 0) - postponed_directive.saved_postponed_directive_base,
                        };
                        assert(token_array.amount >= 0);
                        
                        if(!token_array.amount){
                            report_error(context, postponed_directive.directive, "Expected argument for directive.");
                            goto end;
                        }
                        
                        begin_token_array(context, token_array);
                        
                        //
                        // We now use the usual (non-raw) version of *_token procedures to evaluate the directive.
                        //
                        
                        // :Error Print what the define expanded to.
                        
                        if(postponed_directive.directive_kind == DIRECTIVE_include){
                            // 
                            // @copy_and_paste from the non-expanded case.
                            // 
                            
                            int is_system_include = false;
                            struct string file_name = parse_include_string_after_it_has_been_preprocessed(context, postponed_directive.directive, &is_system_include);
                            
                            struct file *file = get_or_load_file_for_include_string(context, postponed_directive.directive, file_name, is_system_include);
                            if(!file){
                                report_error(context, postponed_directive.directive, "'%.*s' include file not found.", file_name.size, file_name.data);
                                goto end;
                            }
                            
                            maybe_push_file_to_include_stack(context, file, include_record_index, postponed_directive.directive->data);
                        }else{
                            static_if_stack.first->is_true = static_if_evaluate(context) != 0;
                            if(context->should_exit_statement) goto end;
                        }
                        
                        if(in_current_token_array(context)){
                            // 
                            // @note: Currently, we make this an error. I am not 100% that that is the correct call.
                            //        Maybe its the correct call everywhere? 
                            //        We need this to be an error, otherwise the define_parsing_stack might get confused.
                            // 
                            
                            struct string directive_string = token_get_string(postponed_directive.directive);
                            report_error(context, get_current_token(context), "Junk after '#%.*s'.", directive_string.size, directive_string.data);
                            goto end;
                        }
                        
                        //
                        // We have completed the 'postponed_directive', _delete_ the tokens from the array, 
                        // by reseting the 'emitted_tokens' back to where the 'postponed_directive' started.
                        //
                        have_postponed_directive = false;
                        define_parsing_stack_bottom = 0;
                        
                        context->emit_arena.current = (u8 *)postponed_directive.saved_postponed_directive_base;
                        context->in_static_if_condition = 0;
                        
                        if(static_if_stack.first && !static_if_stack.first->is_true){
                            // If we _just_ disabled the current block, goto the code that searches for the next directive.
                            goto jump_because_a_postponed_static_if_was_disabled_and_we_should_search_for_the_next_directive;
                        }
                        
                        include_stack_node->at = token_index + 1;
                        include_stack_node->offset = offset + raw_token->size;
                        goto jump_because_a_postponed_directive_was_executed;
                    }
                    
                    continue;
                }
                
                {   // 
                    // Copy out token.
                    // 
                    
                    struct token *out_token = push_uninitialized_struct(&context->emit_arena, struct token);
                    out_token->type = raw_token->type;
                    out_token->location_index = (s32)include_record_index;
                    out_token->data = include_file->contents.data + offset;
                    out_token->size = raw_token->size;
                    out_token->string_hash = raw_token_string_hash;
                    
                    if(!have_postponed_directive && define_parsing_stack_size == define_parsing_stack_bottom){
                        if(out_token->type == TOKEN_identifier){
                            // @note: Do not apply keywords if we 'have_postponed_directive', because otherwise 
                            //        things like defined(__int64) will error.
                            
                            u64 index = raw_token_string_hash & (globals.keyword_table_size - 1);
                            if(atoms_match(globals.keyword_table[index].keyword, out_token->atom)){
                                out_token->type = globals.keyword_table[index].type;
                            }
                        } 
                    }
                }
                
                if(raw_token->type == TOKEN_whitespace) continue; // We get here when collecting macro arguments.
                
                got_newline = false;
                
                // 
                // Macro handling.
                // 
                
                if(raw_token->type == TOKEN_open_paren){
                    define_parsing_paren_depth += 1;
                    
                    if(got_function_like_define){
                        // This is a function-like define.
                        // Record it to the stack.
                        
                        dynarray_maybe_grow(struct define_parsing_stack, scratch, define_parsing_stack, define_parsing_stack_size, define_parsing_stack_capacity);
                        u64 define_parsing_stack_index = define_parsing_stack_size++;
                        
                        struct define_parsing_stack *node = &define_parsing_stack[define_parsing_stack_index];
                        node->define = got_function_like_define;
                        node->paren_depth = define_parsing_paren_depth-1;
                        node->parameter_token_start = push_data(&context->emit_arena, struct token, 0) - 1; // @note: We just emitted the '('.
                        
                        if(got_function_like_define->builtin_define_type == BUILTIN_DEFINE_defined){
                            continue; // Don't reset `got_function_like_define`.
                        }
                    }
                }
                
                if(raw_token->type == TOKEN_closed_paren){
                    define_parsing_paren_depth -= 1;
                    
                    if(define_parsing_stack_size > define_parsing_stack_bottom && define_parsing_paren_depth == define_parsing_stack[define_parsing_stack_size-1].paren_depth){
                        struct define_parsing_stack *node = &define_parsing_stack[--define_parsing_stack_size];
                        
                        define_to_expand = node->define;
                        define_token = node->parameter_token_start[-1];
                        
                        // Copy the parameter tokens.
                        struct token *parameter_token_start = node->parameter_token_start;
                        struct token *parameter_token_end   = push_data(&context->emit_arena, struct token, 0);
                        
                        smm parameter_token_count = parameter_token_end - parameter_token_start;
                        
                        parameter_token_start = memcpy(push_data(&context->scratch, struct token, parameter_token_count), parameter_token_start, parameter_token_count * sizeof(struct token));
                        
                        struct token_array parameter_tokens = (struct token_array){
                            .data = parameter_token_start,
                            .size = parameter_token_count,
                        };
                        
                        push_to_token_stack(context, parameter_tokens, 0, null);
                        
                        got_function_like_define = null;
                        
                        context->emit_arena.current = (u8 *)(node->parameter_token_start - 1); // We emitted the identifier erroneously just in case it was not the define.
                    }
                }
                
                if(define_to_expand){
                    skip_copy_out_for_object_like_define:;
                    
                    got_function_like_define = 0;
                    got_function_like_define_this_token = 0;
                    
                    struct define_node *define = define_to_expand;
                    
                    dynarray_maybe_grow(struct macro_expansion_record, context->arena, current_compilation_unit->macro_expansion_records, current_compilation_unit->amount_of_macro_expansion_records, macro_expansion_record_capacity);
                    u64 macro_expansion_record_index = current_compilation_unit->amount_of_macro_expansion_records++;
                    u32 macro_expansion_index = (u32)(0x80000000 | macro_expansion_record_index); // @cleanup: Bounds-check?
                    
                    // 
                    // @cleanup: Currently, for a function-like define, the macro-expansion-record points to the ending ')'.
                    //           Instead, it should probably point to the defined identifier. 
                    //           This identifier however, might come from another define. Therefore, the `file_index` should 
                    //           really be a `location_index` that points to the macro-expansion-record for the previous macro.
                    //           
                    //                                                                                 - 03.11.2026
                    // 
                    
                    struct macro_expansion_record *macro_expansion_record = &current_compilation_unit->macro_expansion_records[macro_expansion_record_index];
                    macro_expansion_record->file_index = include_file->file_index;
                    macro_expansion_record->macro_expansion_index = macro_expansion_index;
                    macro_expansion_record->expanded_token = include_file->contents.data + offset;
                    macro_expansion_record->defined_token  = define->name.data;
                    
                    if(!define->is_function_like){
                        if(define->define_generation == context->define_generation){
                            struct token *out = push_uninitialized_data(&context->emit_arena, struct token, define->cached_expanded_tokens.size);
                            memcpy(out, define->cached_expanded_tokens.data, define->cached_expanded_tokens.size * sizeof(*out));
                            for(s64 index = 0; index < define->cached_expanded_tokens.size; index++){
                                out[index].location_index = macro_expansion_index;
                            }
                            continue;
                        }else{
                            define->cached_expanded_tokens.data = push_uninitialized_data(&context->emit_arena, struct token, 0);
                        }
                    }
                    
                    u32 dont_cache = 0;
                    
                    context->rescan_macro_expansion_index = macro_expansion_index;
                    
                    struct token *token = &define_token;
                    
                    while(token != &globals.invalid_token){
                        
                        token = expand_define(context, token, define, macro_expansion_record);
                        
                        if(token){
                            // 
                            // There may be a single token returned, mostly for builtin defines.
                            // 
                            
                            struct token *out_token = push_uninitialized_struct(&context->emit_arena, struct token);
                            out_token->type = token->type;
                            if(define == /*initial_define*/define_to_expand){
                                out_token->location_index = (s32)include_record_index;
                            }else{
                                out_token->location_index = macro_expansion_record->macro_expansion_index;
                            }
                            out_token->atom = token->atom;
                            
                            if(define_parsing_stack_size == define_parsing_stack_bottom){
                                out_token->type = (token->type == TOKEN_identifier_dont_expand_because_it_comes_from_a_fully_expanded_macro) ? TOKEN_identifier : token->type;
                                
                                if(!have_postponed_directive && out_token->type == TOKEN_identifier){
                                    // @note: Do not apply keywords if we 'have_postponed_directive', because otherwise 
                                    //        things like defined(__int64) will error.
                                    
                                    u64 index = out_token->string_hash & (globals.keyword_table_size - 1);
                                    if(atoms_match(globals.keyword_table[index].keyword, out_token->atom)){
                                        out_token->type = globals.keyword_table[index].type;
                                    }
                                } 
                            }
                        }
                        
                        for(token = next_token_define(context); token != &globals.invalid_token; token = next_token_define(context)){
                            
                            if(define_parsing_stack_size == define_parsing_stack_bottom && token->type == TOKEN_whitespace) continue;
                            
                            if(token->type == TOKEN_identifier){
                                // 
                                // Unfortunally, even if we will never expand the define (define_parsing_stack_size != define_parsing_stack_bottom),
                                // we still have to look it up. This is because it may have been fully expanded:
                                // 
                                //    #define M(a) 1
                                //    #define A M(A
                                //    A)
                                //    
                                //    A) -> M(A) -> 1
                                //            ^Fully expanded. Therefore, it does not get expanded in the argument array.
                                //            
                                // In the future, the better soulution might be to expand the arguments as part of the rescanning
                                // and simply also collect the un-expanded arguments.
                                //                                                                - 29.11.2026
                                // 
                                
                                define = lookup_define(context, token->atom);
                                if(define){
                                    if(define->is_disabled){
                                        token->type = TOKEN_identifier_dont_expand_because_it_comes_from_a_fully_expanded_macro;
                                    }else if(define_parsing_stack_size == define_parsing_stack_bottom){
                                        if(define->is_function_like){
                                            // Handle the define, if there is a ')' only after we have found it.
                                            got_function_like_define = define;
                                            got_function_like_define_this_token = 1;
                                        }else{
                                            define_token = *token;
                                            // Handle the define immediately.
                                            dont_cache |= define->is_builtin;
                                            break;
                                        }
                                    }
                                }
                            }
                            
                            struct token *out_token = push_uninitialized_struct(&context->emit_arena, struct token);
                            out_token->type = token->type;
                            out_token->location_index = macro_expansion_index; // @cleanup: For argument tokens we could do better than this.
                            out_token->atom = token->atom;
                            
                            if(define_parsing_stack_size == define_parsing_stack_bottom){
                                out_token->type = (token->type == TOKEN_identifier_dont_expand_because_it_comes_from_a_fully_expanded_macro) ? TOKEN_identifier : token->type;
                                
                                if(!have_postponed_directive && out_token->type == TOKEN_identifier){
                                    // @note: Do not apply keywords if we 'have_postponed_directive', because otherwise 
                                    //        things like defined(__int64) will error.
                                    
                                    u64 index = out_token->string_hash & (globals.keyword_table_size - 1);
                                    if(atoms_match(globals.keyword_table[index].keyword, out_token->atom)){
                                        out_token->type = globals.keyword_table[index].type;
                                    }
                                } 
                            }
                            
                            if(token->type == TOKEN_open_paren){
                                define_parsing_paren_depth += 1;
                                
                                if(got_function_like_define){
                                    // This is a function-like define.
                                    // Record it to the stack.
                                    
                                    dynarray_maybe_grow(struct define_parsing_stack, scratch, define_parsing_stack, define_parsing_stack_size, define_parsing_stack_capacity);
                                    u64 define_parsing_stack_index = define_parsing_stack_size++;
                                    
                                    struct define_parsing_stack *node = &define_parsing_stack[define_parsing_stack_index];
                                    node->define = got_function_like_define;
                                    node->paren_depth = define_parsing_paren_depth-1;
                                    node->parameter_token_start = push_data(&context->emit_arena, struct token, 0) - 1;
                                    
                                    if(got_function_like_define->builtin_define_type == BUILTIN_DEFINE_defined){
                                        continue; // Don't reset `got_function_like_define`.
                                    }
                                }
                            }
                            
                            if(token->type == TOKEN_closed_paren){
                                define_parsing_paren_depth -= 1;
                                
                                if(define_parsing_stack_size > define_parsing_stack_bottom && define_parsing_paren_depth == define_parsing_stack[define_parsing_stack_size-1].paren_depth){
                                    struct define_parsing_stack *node = &define_parsing_stack[--define_parsing_stack_size];
                                    
                                    define = node->define;
                                    define_token = node->parameter_token_start[-1];
                                    
                                    token = &define_token;
                                    
                                    // Copy the parameter tokens.
                                    struct token *parameter_token_start = node->parameter_token_start;
                                    struct token *parameter_token_end   = push_data(&context->emit_arena, struct token, 0);
                                    
                                    smm parameter_token_count = parameter_token_end - parameter_token_start;
                                    
                                    parameter_token_start = memcpy(push_data(&context->scratch, struct token, parameter_token_count), parameter_token_start, parameter_token_count * sizeof(struct token));
                                    
                                    struct token_array parameter_tokens = (struct token_array){
                                        .data = parameter_token_start,
                                        .size = parameter_token_count,
                                    };
                                    
                                    push_to_token_stack(context, parameter_tokens, 0, null);
                                    
                                    context->emit_arena.current = (u8 *)(node->parameter_token_start - 1);
                                    
                                    got_function_like_define = null;
                                    
                                    // Handle the function-like define.
                                    break;
                                }
                            }
                            
                            if(!got_function_like_define_this_token) got_function_like_define = null;
                            got_function_like_define_this_token = 0;
                        }
                    }
                    
                    context->rescan_macro_expansion_index = 0;
                    
                    if(!dont_cache && !define_to_expand->is_function_like && !got_function_like_define && define_parsing_stack_size == define_parsing_stack_bottom && !have_postponed_directive){
                        define_to_expand->cached_expanded_tokens.size = push_uninitialized_data(&context->emit_arena, struct token, 0) - define_to_expand->cached_expanded_tokens.data;
                        define_to_expand->define_generation = context->define_generation;
                    }
                    
                    continue;
                }
                
                if(!got_function_like_define_this_token) got_function_like_define = null;
                got_function_like_define_this_token = 0;
            }
            
            context->include_stack.size -= 1;
            
            if(context->include_stack.size == 0){
                goto double_break;
            }
        }
        
        handle_directive: {
            // 
            // If we get here, we assume the code above found a newline followed by a hash,
            // or in other words a directive. In this case, we should handle this directive.
            // This is sort of a loop, because we could end up with an #ifdef or #else that disables 
            // the current block, in which case, in the end, we search for the next directive
            // and re-enter directive handling. But, we currently use continue to continue the outer loop...
            // 
            
            got_newline = false; // Directives do not eat their newlines, this also needs to be here for 'postponed_directives'.
            
            eat_whitespace_and_comments_raw(context);
            
            if(peek_token_raw(context, TOKEN_newline)){
                // do nothing
                continue;
            }
            
            struct token directive = next_token_raw(context);
            struct string directive_string = token_get_string(&directive);
            
            enum preprocessor_directive directive_kind = DIRECTIVE_invalid;
            
            {
                u64 index = directive.string_hash & (globals.directive_table_size - 1);
                if(atoms_match(globals.directive_table[index].directive, directive.atom)){
                    directive_kind = globals.directive_table[index].type;
                }
            }
            
            if(directive_kind < FIRST_DIRECTIVE_WHICH_SHOULD_BE_STILL_BE_RUN_IN_DISABLED_STATIC_IF){
                
                if(static_if_stack.first && !static_if_stack.first->is_true){
                    // Skip the directive.
                    // @note: This also skips invalid directives in disabled blocks.
                    
                    while(!peek_token_raw(context, TOKEN_newline)){
                        next_token_raw(context);
                    }
                    goto jump_because_a_postponed_static_if_was_disabled_and_we_should_search_for_the_next_directive;
                }
            }
            
            switch(directive_kind){
                case DIRECTIVE_invalid:{
                    if(!static_if_stack.first || static_if_stack.first->is_true){
                        // 
                        // Only report on invalid preprocessor directives, if we are in active code.
                        // This allows writing arbitrary stuff inside of an `#if 0`-block.
                        // 
                        report_error(context, &directive, "Invalid preprocessor directive.");
                        goto end;
                    }
                }break;
                
                case DIRECTIVE_if:{
                    eat_whitespace_and_comments_raw(context);
                    
                    if(peek_token_raw(context, TOKEN_newline)){
                        report_error(context, &directive, "Expected an argument after '#if'.");
                        goto end;
                    }
                    
                    // disable the static_if_evaluate if it doesn't matter anyway
                    if(!static_if_stack.first || static_if_stack.first->is_true){
                        //
                        // 'node->is_true' will be set accordingly in the 'postponed_directive' code.
                        //
                        struct static_if_stack_node *node = push_struct(scratch, struct static_if_stack_node);
                        node->is_true = 1;
                        node->token = push_token_copy(&context->scratch, directive);
                        sll_push_front(static_if_stack, node);
                        
                        assert(!have_postponed_directive);
                        have_postponed_directive = true;
                        postponed_directive.directive = node->token;
                        postponed_directive.saved_postponed_directive_base = push_data(&context->emit_arena, struct token, 0);
                        postponed_directive.directive_kind = directive_kind;
                        define_parsing_stack_bottom = define_parsing_stack_size;
                        context->in_static_if_condition = 1;
                        
                        end_counter(context, handle_directive);
                        continue;
                    }else{
                        while(!peek_token_raw(context, TOKEN_newline)){
                            next_token_raw(context);
                        }
                    }
                    
                    // @note: value will always be '0' if this '#if' is contained in a '#if 0' block
                    struct static_if_stack_node *node = push_struct(scratch, struct static_if_stack_node);
                    node->is_true = 0;
                    node->token = push_token_copy(&context->scratch, directive);
                    
                    sll_push_front(static_if_stack, node);
                }break;
                
                case DIRECTIVE_elif:{
                    
                    struct static_if_stack_node *node = static_if_stack.first;
                    
                    eat_whitespace_and_comments_raw(context);
                    if(peek_token_raw(context, TOKEN_newline)){
                        report_error(context, &directive, "Expected an argument after '#elif'.");
                        goto end;
                    }
                    
                    if(!node){
                        report_error(context, &directive, "'#elif' without matching '#if'.");
                        goto end;
                    }
                    
                    if(node->token->location_index != directive.location_index){
                        begin_error_report(context);
                        report_error(context, &directive, "'#elif' matches '#%.*s' in different file.", node->token->size, node->token->data);
                        report_error(context, node->token, "... Here is '#%.*s' it matches.", node->token->size, node->token->data);
                        end_error_report(context);
                        goto end;
                    }
                    
                    if(node->is_else){
                        begin_error_report(context);
                        report_error(context, &directive, "'#elif' after '#else'.");
                        report_error(context, node->token, "... Here is the previous '#else'.");
                        end_error_report(context);
                        goto end;
                    }
                    
                    //
                    // @WARNING: we edit 'node' directly, as the '#if' that it was previously is not needed anymore.
                    //
                    node->token = push_token_copy(&context->scratch, directive);
                    
                    // 
                    // First check whether the current '#if' (node) was not disabled by a outer #if, e.g.:
                    // 
                    //    #if 0
                    //       #if 1   // <- this is 'node' (disabled by outer #if).
                    //       #elif 1 // <- this is us.
                    //       #endif
                    //    #endif
                    //    
                    // We do this by checking whether it is a top level #if (node->next == null)
                    // or whether the outer #if is enabled (node->next->is_true).
                    // 
                    if(!node->next || node->next->is_true){
                        if(node->is_true || node->is_disabled_elif){
                            // 
                            // If the 'node' is enabled (is_true) this means (as we are an #elif),
                            // we are disabled. 
                            // 
                            // If the previous node is an disabled #elif, e.g:
                            //   
                            //   #if 1
                            //   #elif 1 <- this is 'node'.
                            //   #elif X <- this is us.
                            //   #endif
                            // 
                            // Then we are also disabled.
                            // 
                            
                            node->is_true = false;
                            node->is_disabled_elif = true;
                            
                            // Skip the condition as we are ignoring it.
                            while(!peek_token_raw(context, TOKEN_newline)) next_token_raw(context);
                        }else{
                            //
                            // We should be enabled depending on our condition, 
                            // 'node->is_true' will be set accordingly in the 'postponed_directive' code.
                            //
                            node->is_true = true;
                            
                            assert(!have_postponed_directive);
                            have_postponed_directive = true;
                            postponed_directive.directive = push_token_copy(&context->scratch, directive);
                            postponed_directive.saved_postponed_directive_base = push_data(&context->emit_arena, struct token, 0);
                            postponed_directive.directive_kind = directive_kind;
                            define_parsing_stack_bottom = define_parsing_stack_size;
                            context->in_static_if_condition = 1;
                            
                            end_counter(context, handle_directive);
                            continue;
                        }
                    }else{
                        // 
                        // If there was an outer #if and it disabled this #if (node), 
                        // the #if should also be disabled.
                        // 
                        assert(!node->is_true);
                        
                        // Skip the condition as we are ignoring it.
                        while(!peek_token_raw(context, TOKEN_newline)) next_token_raw(context);
                    }
                }break; 
                case DIRECTIVE_ifdef:
                case DIRECTIVE_ifndef:{
                    eat_whitespace_and_comments_raw(context);
                    if(!peek_token_raw(context, TOKEN_identifier)){
                        report_error(context, &directive, "Expected an identifier.");
                        goto end;
                    }
                    struct token defined_identifier = next_token_raw(context);
                    
                    b32 evaluates_to_true = false;
                    if(!static_if_stack.first || static_if_stack.first->is_true){
                        b32 is_defined = lookup_define(context, defined_identifier.atom) != null;
                        evaluates_to_true = (directive_kind == DIRECTIVE_ifdef) ? is_defined : !is_defined;
                    }
                    
                    struct static_if_stack_node *node = push_struct(scratch, struct static_if_stack_node);
                    node->is_true = evaluates_to_true;
                    node->token = push_token_copy(&context->scratch, directive);
                    
                    sll_push_front(static_if_stack, node);
                }break;
                case DIRECTIVE_else:{
                    struct static_if_stack_node *node = static_if_stack.first;
                    
                    if(!node){
                        report_error(context, &directive, "'#else' without matching '#if'.");
                        goto end;
                    }
                    
                    if(node->token->location_index != directive.location_index){
                        begin_error_report(context);
                        report_error(context, &directive, "'#else' matches '#%.*s' in different file.", node->token->size, node->token->data);
                        report_error(context, node->token, "... Here is '#%.*s' it matches.", node->token->size, node->token->data);
                        end_error_report(context);
                        goto end;
                    }
                    
                    if(node->is_else){
                        begin_error_report(context);
                        report_error(context, &directive, "Double '#else'.");
                        report_error(context, node->token, "... Here is the previous '#else'.");
                        end_error_report(context);
                        goto end;
                    }
                    
                    //
                    // @WARNING: we edit 'node' directly, as the '#if' that it was previously is not needed anymore.
                    //
                    node->is_else = true; // save that it was an else
                    node->token = push_token_copy(&context->scratch, directive);
                    
                    // if 'node' is a top level '#if' or if the '#if' is active (i.e '#if 1')
                    if(!node->next || node->next->is_true){
                        if(node->is_true || node->is_disabled_elif){
                            // we are an '#else' or '#elif' after a '#if 1', thus we are false
                            node->is_true = false;
                        }else{
                            node->is_true = true;
                        }
                    }else{
                        assert(!node->is_true);
                    }
                }break;
                case DIRECTIVE_endif:{
                    struct static_if_stack_node *node = static_if_stack.first;
                    
                    if(!node){
                        report_error(context, &directive, "'#endif' without matching '#if'");
                        goto end;
                    }
                    
                    if(node->token->location_index != directive.location_index){
                        begin_error_report(context);
                        report_error(context, &directive, "'#endif' matches '#%.*s' in different file.", node->token->size, node->token->data);
                        report_error(context, node->token, "... Here is '#%.*s' it matches.", node->token->size, node->token->data);
                        end_error_report(context);
                        goto end;
                    }
                    
                    sll_pop_front(static_if_stack);
                }break;
                
                case DIRECTIVE_define:{
                    context->define_generation++;
                    
                    begin_counter(context, define_parsing);
                    
                    eat_whitespace_and_comments_raw(context);
                    if(!peek_token_raw(context, TOKEN_identifier)){
                        report_error(context, &directive, "Expected an identifier after '#define'.");
                        goto end;
                    }
                    struct token defined_identifier = next_token_raw(context);
                    struct atom name = defined_identifier.atom;
                    
                    struct define_argument_list arguments = zero_struct;
                    
                    b32 is_function_like = false;
                    b32 is_varargs = false;
                    if(peek_token_eat_raw(context, TOKEN_open_paren)){
                        is_function_like = true;
                        eat_whitespace_and_comments_raw(context);
                        
                        if(!peek_token_eat_raw(context, TOKEN_closed_paren)){
                            do{
                                eat_whitespace_and_comments_raw(context);
                                
                                if(peek_token_eat_raw(context, TOKEN_dotdotdot)){
                                    is_varargs = true;
                                    
                                    struct define_argument *node = push_struct(scratch, struct define_argument);
                                    node->argument = globals.keyword__VA_ARGS__;
                                    node->stringify_index = -1;
                                    
                                    sll_push_back(arguments, node);
                                    node->argument_index = arguments.count;
                                    arguments.count += 1;
                                    
                                    eat_whitespace_and_comments_raw(context); // allow #define UNUSED( ... )
                                    break;
                                }else if(!peek_token_raw(context, TOKEN_identifier)){
                                    report_error(context, &defined_identifier, "Expected a parameter in function-like macro definition.");
                                    goto end;
                                }
                                
                                struct token define_argument_token = next_token_raw(context);
                                
                                struct define_argument *node = push_struct(scratch, struct define_argument);
                                node->argument = define_argument_token.atom;
                                node->stringify_index = -1;
                                for(struct define_argument *old_arg = arguments.first; old_arg; old_arg = old_arg->next){
                                    if(atoms_match(old_arg->argument, node->argument)){
                                        report_error(context, &define_argument_token, "Two arguments have the same identifier.");
                                        goto end;
                                    }
                                }
                                
                                sll_push_back(arguments, node);
                                node->argument_index = arguments.count;
                                arguments.count += 1;
                                
                                eat_whitespace_and_comments_raw(context);
                                
                                if(peek_token_eat_raw(context, TOKEN_dotdotdot)){
                                    // gcc extension to name va-args argument.
                                    is_varargs = true;
                                    break;
                                }
                                
                            }while(peek_token_eat_raw(context, TOKEN_comma));
                            
                            expect_token_raw(context, &defined_identifier, TOKEN_closed_paren, "Expected ')' at the end of function-like macro definition.");
                        }
                    }
                    
                    eat_whitespace_and_comments_raw(context); // eat unnecessary leading whitespace.
                    
                    if(peek_token_raw(context, TOKEN_hashhash)){
                        report_error(context, push_token_copy(&context->scratch, get_current_token_raw(context)), "'##' at the beginning of a macro replacement list is illegal.");
                        goto end;
                    }
                    
                    struct replacement_list replacement_list = zero_struct;
                    smm define_amount   = 0;
                    smm stringify_count = 0;
                    struct token *define_tokens = null;
                    smm token_stack_node_count = 0;
                    
                    // :newline_at_the_end_of_the_file
                    // 
                    // We don't have to worry about the file ending and not having a newline at the end,
                    // as we put a newline at the end of the file.
                    // 
                    while(!peek_token_raw(context, TOKEN_newline)){
                        b32 handled = false;
                        
                        if(peek_token_raw(context, TOKEN_identifier)){
                            struct token ident = get_current_token_raw(context);
                            struct define_argument *arg = lookup_define_argument(arguments, &ident);
                            if(arg){
                                next_token_raw(context);
                                handled = true;
                                
                                // We need to lookahead for the ##, but we cannot eat the tokens because that will cause the whitespaces
                                // to be incorrectly eaten and not added to the array.
                                struct include_stack_node *argument_node = &context->include_stack.nodes[context->include_stack.size - 1]; // Guaranteed != 0, because last token was not newline.
                                for(smm lookahead = argument_node->at, offset = 0; lookahead < argument_node->tokens.amount; lookahead++){
                                    if(argument_node->tokens.data[lookahead].type == TOKEN_hashhash){
                                        argument_node->at = lookahead;
                                        argument_node->offset += offset;
                                        break;
                                    }
                                    
                                    if(argument_node->tokens.data[lookahead].type != TOKEN_whitespace) break;
                                    offset += argument_node->tokens.data[lookahead].size;
                                }
                                
                                struct define_replacement_node *replacement = push_struct(&context->scratch, struct define_replacement_node);
                                
                                if(peek_token_raw(context, TOKEN_hashhash)){
                                    struct token hashhash = next_token_raw(context);
                                    
                                    eat_whitespace_and_comments_raw(context);
                                    
                                    replacement->kind = DEFINE_REPLACEMENT_hashhash;
                                    replacement->prefix_argument  = arg->argument_index;
                                    replacement->postfix_argument = -1;
                                    
                                    token_stack_node_count += 3; // Prefix, merged, postfix.
                                    
                                    if(peek_token_raw(context, TOKEN_newline)){
                                        report_error(context, &hashhash, "'##' at the end of a macro replacement list is illegal.");
                                        goto end;
                                    }
                                    
                                    // @note: skip the 'postfix_token' in any case
                                    struct token postfix_token = next_token_raw(context);
                                    replacement->postfix_token = push_token_copy(&context->scratch, postfix_token);
                                    
                                    if(postfix_token.type == TOKEN_identifier){
                                        struct define_argument *other_arg = lookup_define_argument(arguments, &postfix_token);
                                        if(other_arg){
                                            replacement->postfix_argument = other_arg->argument_index;
                                        }
                                    }
                                }else{
                                    arg->needs_to_be_expanded_count += 1;
                                    
                                    replacement->kind = DEFINE_REPLACEMENT_argument;
                                    replacement->argument_index = arg->argument_index;
                                    replacement->argument       = arg;
                                    replacement->needs_to_be_expanded_counter = arg->needs_to_be_expanded_count;
                                    
                                    token_stack_node_count += 1;
                                }
                                sll_push_back(replacement_list, replacement);
                            }
                        }else if(is_function_like && peek_token_raw(context, TOKEN_hash)){
                            handled = true;
                            struct token hash = next_token_raw(context);
                            eat_whitespace_and_comments_raw(context);
                            struct define_argument *arg = null;
                            if(peek_token_raw(context, TOKEN_identifier)){
                                struct token ident = next_token_raw(context);
                                arg = lookup_define_argument(arguments, &ident);
                            }
                            
                            if(!arg){
                                report_error(context, &hash, "Expected a formal argument after '#' in macro replacement list for '%.*s'.", defined_identifier.size, defined_identifier.data);
                                goto end;
                            }
                            
                            if(arg->stringify_index == -1) arg->stringify_index = stringify_count++;
                            
                            struct define_replacement_node *replacement = push_struct(&context->scratch, struct define_replacement_node);
                            replacement->kind = DEFINE_REPLACEMENT_hash;
                            replacement->stringify_index = arg->stringify_index;
                            
                            token_stack_node_count += 1;
                            
                            sll_push_back(replacement_list, replacement);
                        }else if(peek_token_raw(context, TOKEN_hashhash)){
                            handled = true;
                            struct token hashhash = next_token_raw(context);
                            eat_whitespace_and_comments_raw(context);
                            if(peek_token_raw(context, TOKEN_newline)){
                                report_error(context, &hashhash, "'##' at the end of a macro replacement list is illegal.");
                                goto end;
                            }
                            
                            struct define_replacement_node *replacement = push_struct(&context->scratch, struct define_replacement_node);
                            replacement->kind = DEFINE_REPLACEMENT_hashhash;
                            replacement->prefix_argument  = -1;
                            replacement->postfix_argument = -1;
                            
                            token_stack_node_count += 3; // Prefix, merged, postfix.
                            
                            replacement->postfix_token = push_token_copy(context->arena, next_token_raw(context));
                            
                            if(replacement->postfix_token->type == TOKEN_identifier){
                                struct token *ident = replacement->postfix_token;
                                struct define_argument *arg = lookup_define_argument(arguments, ident);
                                if(arg){
                                    replacement->postfix_argument = arg->argument_index;
                                }
                            }
                            sll_push_back(replacement_list, replacement);
                        }
                        
                        if(!handled){
                            //
                            // if the token was not a special case above, we want to add it to a 'DEFINE_REPLACEMENT_tokens'
                            // if the last one is already a 'DEFINE_REPLACEMENT_tokens' just add it to that one.
                            // Otherwise we have to create a new one!
                            //
                            // @WARNING: We Daisy-Chain the tokens within the 'DEFINE_REPLACEMENT_tokens'.
                            //           This is possible, as if we hit another case, we end the current array.
                            //           Thus we never push other memory in the middle of an array.
                            //           This is sort of spoopy tho.   
                            //                                                        20.11.2021
                            if(replacement_list.last && replacement_list.last->kind == DEFINE_REPLACEMENT_tokens){
                                //
                                // We alread have a 'DEFINE_REPLACEMENT_tokens' add the token to this entry
                                //
                                assert(replacement_list.last->tokens.data == define_tokens);
                                assert(context->scratch.current == (u8 *)(define_tokens + define_amount));
                            }else{
                                //
                                // First push the new node.
                                //
                                struct define_replacement_node *replacement = push_struct(&context->scratch, struct define_replacement_node);
                                replacement->kind = DEFINE_REPLACEMENT_tokens;
                                sll_push_back(replacement_list, replacement);
                                
                                token_stack_node_count += 1;
                                
                                //
                                // Then fill out the token array!
                                //
                                assert(!define_tokens);
                                define_tokens   = push_data(scratch, struct token, 0);
                                define_amount   = 0;
                                
                                replacement->tokens.data = define_tokens;
                            }
                            
                            define_amount++;
                            *push_uninitialized_struct(&context->scratch, struct token) = next_token_raw(context);
                            replacement_list.last->tokens.amount = define_amount;
                        }else{
                            
                            // reset the define_token array
                            define_amount   = 0;
                            define_tokens = null;
                        }
                    }
                    
                    struct define_node *redecl = lookup_define(context, name);
                    if(!redecl){
                        struct define_node *new_node = push_struct(scratch, struct define_node);
                        new_node->replacement_list   = replacement_list;
                        new_node->name               = name;
                        new_node->defined_token      = push_token_copy(&context->scratch, defined_identifier);
                        new_node->arguments          = arguments;
                        new_node->stringify_count    = stringify_count;
                        new_node->is_function_like   = is_function_like;
                        new_node->is_varargs         = is_varargs;
                        new_node->token_stack_node_count = token_stack_node_count;
                        new_node->define_generation = -1;
                        
                        register_define(context, new_node);
                    }else{
                        
                        if(redecl->defined_token == &globals.invalid_token){
                            report_error(context, &defined_identifier, "Cannot use '%.*s' as a macro name.", redecl->name.size, redecl->name.data);
                            goto end;
                        }
                        
                        
                        // "An identifier currently defined as an object-like macro [...] shall not be
                        //  redefined unless the second definition is a object like macro and the two
                        //  replacement lists are identical."
                        
                        // @sigh: this was a bit more well defined when we still used to have two
                        //        linear arrays for 'replacement_lists', but this should be fine.
                        //                                                        -09.11.2020
                        
                        struct define_replacement_node *decl_list   = replacement_list.first;
                        struct define_replacement_node *redecl_list = redecl->replacement_list.first;
                        
                        b32 defines_are_equivalent = true;
                        
                        while(decl_list != null && redecl_list != null){
                            if(decl_list->kind != redecl_list->kind){
                                defines_are_equivalent = false;
                                break;
                            }
                            
                            switch(decl_list->kind){
                                case DEFINE_REPLACEMENT_tokens:{
                                    u32 i = 0;
                                    u32 j = 0;
                                    
                                    struct token_array tokens = decl_list->tokens;
                                    struct token_array redecl_tokens = redecl_list->tokens;
                                    
                                    while(true){
                                        while(i < tokens.amount &&
                                                (tokens.data[i].type == TOKEN_whitespace)) i++;
                                        
                                        while(j < redecl_tokens.amount &&
                                                (redecl_tokens.data[j].type == TOKEN_whitespace)) j++;
                                        
                                        if(i == tokens.amount || j == redecl_tokens.amount){
                                            if(i != tokens.amount || j != redecl_tokens.amount){
                                                defines_are_equivalent = false;
                                            }
                                            break;
                                        }
                                        
                                        if(!atoms_match(tokens.data[i].atom, redecl_tokens.data[j].atom)){
                                            defines_are_equivalent = false;
                                            break;
                                        }else{
                                            i += 1;
                                            j += 1;
                                        }
                                    }
                                }break;
                                case DEFINE_REPLACEMENT_argument:{
                                    if(decl_list->argument_index != redecl_list->argument_index){
                                        defines_are_equivalent = false;
                                    }
                                }break;
                                case DEFINE_REPLACEMENT_hash:{
                                    if(decl_list->stringify_index != redecl_list->stringify_index){
                                        defines_are_equivalent = false;
                                    }
                                }break;
                                case DEFINE_REPLACEMENT_hashhash:{
                                    if(decl_list->prefix_argument != redecl_list->prefix_argument ||
                                            decl_list->postfix_argument != redecl_list->postfix_argument){
                                        defines_are_equivalent = false;
                                    }
                                }break;
                                invalid_default_case();
                            }
                            
                            if(!defines_are_equivalent)break;
                            
                            decl_list   = decl_list->next;
                            redecl_list = redecl_list->next;
                        }
                        
                        // both have to be null at the end.
                        defines_are_equivalent = defines_are_equivalent && decl_list == redecl_list;
                        
                        // "Likewise, an identifier currently defined as a function-like macro shall not
                        //  be redefined by another '#define ' preprocessing directive unless the second
                        //  definition is a function-like macro definition that has the same number and
                        //  spelling of parameters, and the two replacement lists are identical."
                        
                        defines_are_equivalent = defines_are_equivalent && (redecl->is_function_like == (u32)is_function_like);
                        
                        if(defines_are_equivalent && is_function_like && (!sll_is_empty(redecl->arguments) || !sll_is_empty(arguments))){
                            // function like macros
                            
                            struct define_argument *redecl_it = redecl->arguments.first;
                            struct define_argument *decl_it = arguments.first;
                            for(; redecl_it && decl_it; redecl_it = redecl_it->next, decl_it = decl_it->next){
                                if(!atoms_match(redecl_it->argument, decl_it->argument)){
                                    defines_are_equivalent = false;
                                    break;
                                }
                            }
                            
                            if(redecl_it || decl_it){
                                defines_are_equivalent = false;
                            }else{
                                // we expect this to be true, so no fast path for '!='
                                assert(redecl->arguments.count == arguments.count);
                            }
                        }
                        
                        if(!defines_are_equivalent){
                            begin_error_report(context);
                            report_warning(context, WARNING_incompatible_redefinition_of_macro, &defined_identifier, "Redefinition of macro '%.*s'.", name.size, name.data);
                            if(redecl->defined_token->location_index == -1){
                                // @error: Print the actual definition.
                                report_warning(context, WARNING_incompatible_redefinition_of_macro, redecl->defined_token, "The previous definition was the predefined or a commandline argument.");
                            }else{
                                report_warning(context, WARNING_incompatible_redefinition_of_macro, redecl->defined_token, "... Here is the previous definition.");
                            }
                            end_error_report(context);
                            
                            redecl->replacement_list   = replacement_list;
                            redecl->name               = name;
                            redecl->defined_token      = push_token_copy(&context->scratch, defined_identifier);
                            redecl->arguments          = arguments;
                            redecl->stringify_count    = stringify_count;
                            redecl->is_function_like   = is_function_like;
                            redecl->is_varargs         = is_varargs;
                            redecl->token_stack_node_count = token_stack_node_count;
                            redecl->define_generation = -1;
                        }
                    }
                    
                    end_counter(context, define_parsing);
                }break;
                case DIRECTIVE_undef:{
                    context->define_generation++;
                    
                    eat_whitespace_and_comments_raw(context);
                    if(!peek_token_raw(context, TOKEN_identifier)){
                        report_error(context, &directive, "Expected an identifier after '#undef'.");
                        goto end;
                    }
                    
                    struct token undef_token = next_token_raw(context);
                    int removed_define = remove_define(context, undef_token.atom);
                    
                    if(!removed_define){
                        report_warning(context, WARNING_undef_on_undefined, &undef_token, "'#undef' on undefined identifier.");
                    }
                }break;
                
                case DIRECTIVE_embed:
                case DIRECTIVE_include:
                case DIRECTIVE_include_next:{
                    
                    eat_whitespace_and_comments_raw(context);
                    
                    // 
                    // If the directive matches '#include "q-char-sequence" newline',
                    // or '#include <h-char-sequence> newline', handle the include immediately,
                    // else postpone the #include and handle it after preprocessing.
                    // 
                    
                    struct string file_name = zero_struct;
                    int is_system_include = false;
                    
                    if(peek_token_raw(context, TOKEN_string_literal)){
                        is_system_include = false;
                        
                        struct token file_name_token = next_token_raw(context);
                        file_name = strip_prefix_and_quotes(token_get_string(&file_name_token));
                    }else if(peek_token_raw(context, TOKEN_smaller)){
                        is_system_include = true;
                        
                        struct token smaller = next_token_raw(context);
                        
                        while(!peek_token_raw(context, TOKEN_bigger) && !peek_token_raw(context, TOKEN_newline)){
                            next_token_raw(context);
                        }
                        
                        if(peek_token_raw(context, TOKEN_newline)){
                            report_error(context, push_token_copy(&context->scratch, get_current_token_raw(context)), "Newline in system include path.");
                            goto end;
                        }
                        
                        struct token bigger = next_token_raw(context);
                        
                        u8 *string_start = smaller.data + 1;
                        u8 *string_end   = bigger.data;
                        file_name = create_string(string_start, string_end - string_start);
                        
                        assert(smaller.type == TOKEN_smaller && smaller.data);
                        assert(bigger.type  == TOKEN_bigger  && bigger.data);
                    }
                    
                    if(directive_kind == DIRECTIVE_include){
                        if(file_name.data){
                            
                            // We have do handle the junk ourselves, as we will push new tokens.
                            eat_whitespace_and_comments_raw(context);
                            if(!peek_token_raw(context, TOKEN_newline)){
                                report_warning(context, WARNING_junk_after_directive, push_token_copy(&context->scratch, get_current_token_raw(context)), "Junk after '#%.*s'.", directive_string.size, directive_string.data);
                            }
                            
                            while(!peek_token_raw(context, TOKEN_newline)){
                                next_token_raw(context);
                            }
                            got_newline = true;
                            
                            struct file *file = get_or_load_file_for_include_string(context, &directive, file_name, is_system_include);
                            if(!file){
                                report_error(context, &directive, "'%.*s' include file not found.", file_name.size, file_name.data);
                                goto end;
                            }
                            
                            maybe_push_file_to_include_stack(context, file, directive.location_index, directive.data);
                            continue;
                        }else{
                            assert(!have_postponed_directive);
                            
                            //
                            // Postpone the '#include' as it has to be preprocessed before evaluating it.
                            //
                            postponed_directive.saved_postponed_directive_base = push_data(&context->emit_arena, struct token, 0);
                            postponed_directive.directive = push_token_copy(&context->scratch, directive);
                            postponed_directive.directive_kind = directive_kind;
                            
                            define_parsing_stack_bottom = define_parsing_stack_size;
                            have_postponed_directive = true;
                            continue;
                        }
                    }else if(directive_kind == DIRECTIVE_include_next){
                        
                        if(!file_name.data){
                            report_error(context, &directive, "Expected a \"\"-Include or <>-Include string after #include_next (macros are currently not expanded).");
                            goto end;
                        }
                        
                        // We have do handle the junk ourselves, as we will push new tokens.
                        eat_whitespace_and_comments_raw(context);
                        if(!peek_token_raw(context, TOKEN_newline)){
                            report_warning(context, WARNING_junk_after_directive, push_token_copy(&context->scratch, get_current_token_raw(context)), "Junk after '#%.*s'.", directive_string.size, directive_string.data);
                        }
                        
                        while(!peek_token_raw(context, TOKEN_newline)){
                            next_token_raw(context);
                        }
                        got_newline = true;
                        
                        struct file *parent_file = globals.file_table.data[token_get_file_index(current_compilation_unit, &directive)];
                        
                        struct file *next_include = get_or_load_file_by_walking_system_include_directories(context, file_name, parent_file);
                        if(!next_include){
                            report_error(context, &directive, "'%.*s' include_next file not found.", file_name.size, file_name.data);
                            goto end;
                        }
                        
                        maybe_push_file_to_include_stack(context, next_include, directive.location_index, directive.data);
                        continue;
                    }else if(directive_kind == DIRECTIVE_embed){
                        assert(!have_postponed_directive); // @paranoid
                        
                        if(!file_name.data){
                            report_error(context, &directive, "Expected a \"\"-Include or <>-Include string after #embed (macros are currently not expanded).");
                            goto end;
                        }
                        
                        struct token_array prefix   = zero_struct;
                        struct token_array suffix   = zero_struct;
                        struct token_array if_empty = zero_struct;
                        
                        // 
                        // #embed "file"
                        // #embed "file" limit(10) prefix(0x01) suffix(,) if_empty(error)
                        // 
                        eat_whitespace_and_comments_raw(context);
                        while(peek_token_raw(context, TOKEN_identifier)){
                            struct token parameter = next_token_raw(context);
                            
                            eat_whitespace_and_comments_raw(context);
                            if(!peek_token_eat_raw(context, TOKEN_open_paren)){
                                report_syntax_error(context, &parameter, "Expected a '(' after #embed-parameter.");
                                goto end;
                            }
                            
                            struct token_array tokens = zero_struct;
                            tokens.data = push_data(&context->scratch, struct token, 0);
                            
                            // @cleanup: This should allow for "pp-balanced-token".
                            while(!peek_token_raw(context, TOKEN_closed_paren) && !peek_token_raw(context, TOKEN_newline)){
                                *push_struct(&context->scratch, struct token) = next_token_raw(context);
                            }
                            
                            tokens.size = push_data(&context->scratch, struct token, 0) - tokens.data;
                            
                            if(!peek_token_eat_raw(context, TOKEN_closed_paren)){
                                // :Error
                                report_syntax_error(context, &parameter, "Expected a ')' for #embed-parameter.");
                                goto end;
                            }
                            
                            struct string parameter_string = token_get_string(&parameter);
                            
                            if(string_match(parameter_string, string("prefix")) || string_match(parameter_string, string("__prefix__"))){
                                prefix = tokens;
                            }else if(string_match(parameter_string, string("suffix")) || string_match(parameter_string, string("__suffix__"))){
                                suffix = tokens;
                            }else if(string_match(parameter_string, string("if_empty")) || string_match(parameter_string, string("__if_empty__"))){
                                if_empty = tokens;
                            }else if(string_match(parameter_string, string("limit")) || string_match(parameter_string, string("__limit__"))){
                                // @incomplete: limit.
                                report_error(context, &parameter, "#embed-parameter 'limit' is currently unsupported.");
                                goto end;
                            }else{
                                report_error(context, &parameter, "Unknown #embed-parameter.");
                                goto end;
                            }
                        }
                        
                        struct file *parent_file = globals.file_table.data[token_get_file_index(current_compilation_unit, &directive)];
                        
                        if(is_system_include){
                            // @incomplete
                            report_error(context, &directive, "<>-#embed currently not supported.");
                            goto end;
                        }
                        
                        // 
                        // Currently, we are only supporting ""-embed, and we are not caching the files.
                        // 
                        struct string path = strip_file_name(string_from_cstring(parent_file->absolute_file_path));
                        struct string absolute_file_path = canonicalize_slashes(concatenate_file_paths(&context->scratch, path, file_name));
                        struct os_file file = load_file_into_arena((char *)absolute_file_path.data, context->arena);
                        
                        if(file.file_does_not_exist){
                            report_error(context, &directive, "File '%.*s' does not exist.", absolute_file_path.size, absolute_file_path.data);
                            goto end;
                        }
                        
                        if(file.size >= giga_bytes(4)){
                            report_error(context, &directive, "File '%.*s' is >= 4GiB. This is currently not supported.", absolute_file_path.size, absolute_file_path.data);
                        }
                        
                        smm embed_token_count = prefix.size + suffix.size + (file.size ? 1 : if_empty.size);
                        smm embed_token_at = 0;
                        struct token *embed_tokens = push_uninitialized_data(&context->emit_arena, struct token, embed_token_count);
                        
                        if(file.size){
                            
                            for(smm index = 0; index < prefix.size; index++){
                                if(prefix.data[index].type == TOKEN_whitespace) continue;
                                embed_tokens[embed_token_at++] = prefix.data[index];
                            }
                            
                            // @hmm: We could consider expanding this into the sequence specified
                            //       If the file size is small.
                            //       This would allow for most use cases for #embed outside of
                            //       character arrays, while also getting the speed-up for large files.
                            struct token *embed_token = &embed_tokens[embed_token_at++];
                            *embed_token = directive;
                            embed_token->type = TOKEN_embed;
                            embed_token->data = file.data;
                            embed_token->size = (u32)file.size; // @cleanup: in the future we could maybe use the string hash also to have the high part of the file size, but on windows the executable cannot be more than 4 GiB anyway.
                            
                            for(smm index = 0; index < suffix.size; index++){
                                if(suffix.data[index].type == TOKEN_whitespace) continue;
                                embed_tokens[embed_token_at++] = suffix.data[index];
                            }
                        }else{
                            for(smm index = 0; index < if_empty.size; index++){
                                if(if_empty.data[index].type == TOKEN_whitespace) continue;
                                embed_tokens[embed_token_at++] = if_empty.data[index];
                            }
                        }
                        
                        context->emit_arena.current = (u8 *)(embed_tokens + embed_token_at);
                        
                    }else invalid_code_path;
                }break;
                case DIRECTIVE_error:{
                    eat_whitespace_and_comments_raw(context);
                    
                    struct string_list error_list = zero_struct;
                    while(!peek_token_raw(context, TOKEN_newline)){
                        struct token token = next_token_raw(context);
                        struct string token_string = push_token_string(context, &token, true);
                        string_list_postfix(&error_list, &context->scratch, token_string);
                    }
                    
                    struct string flattened = string_list_flatten(error_list, &context->scratch);
                    
                    report_error(context, &directive, "#error: %.*s", flattened.size, flattened.data);
                    goto end;
                }break; 
                case DIRECTIVE_warning:{
                    eat_whitespace_and_comments_raw(context);
                    
                    struct string_list warning_list = zero_struct;
                    while(!peek_token_raw(context, TOKEN_newline)){
                        struct token token = next_token_raw(context);
                        struct string token_string = push_token_string(context, &token, true);
                        string_list_postfix(&warning_list, &context->scratch, token_string);
                    }
                    
                    struct string flattened = string_list_flatten(warning_list, &context->scratch);
                    
                    report_warning(context, WARNING_preprocessor_warning, &directive, "#warning: %.*s", flattened.size, flattened.data);
                }break;
                case DIRECTIVE_pragma:{
                    eat_whitespace_and_comments_raw(context);
                    
                    struct token pragma_directive = expect_token_raw(context, &directive, TOKEN_identifier, "Expected a directive after '#pragma'.");
                    
                    if(atoms_match(pragma_directive.atom, globals.pragma_once)){
                        struct pragma_once_list_node *node = push_struct(&context->scratch, struct pragma_once_list_node);
                        node->file = globals.file_table.data[token_get_file_index(current_compilation_unit, &pragma_directive)];
                        
                        sll_push_back(context->pragma_once_file_list, node);
                    }else if(atoms_match(pragma_directive.atom, globals.pragma_pack)){
                        
                        struct token *pragma_pack_token = push_uninitialized_struct(&context->emit_arena, struct token);
                        *pragma_pack_token = pragma_directive;
                        pragma_pack_token->type = TOKEN_pragma_pack;
                        continue;
                    }else if(atoms_match(pragma_directive.atom, globals.pragma_comment)){
                        
                        // 
                        // #pragma comment(<directive>, ...)
                        // 
                        
                        eat_whitespace_and_comments_raw(context);
                        expect_token_raw(context, &pragma_directive, TOKEN_open_paren, "Expected a '(' after '#pragma comment'.");
                        
                        eat_whitespace_and_comments_raw(context);
                        struct token pragma_comment_directive = expect_token_raw(context, &pragma_directive, TOKEN_identifier, "Expected a directive after '#pragma comment('.");
                        
                        struct token string_literal = {0};
                        
                        eat_whitespace_and_comments_raw(context);
                        if(peek_token_eat_raw(context, TOKEN_comma)){
                            
                            eat_whitespace_and_comments_raw(context);
                            string_literal = expect_token_raw(context, &pragma_comment_directive, TOKEN_string_literal, "Expected a string literal after '#pragma comment(lib, '.");
                            if(string_literal.type != TOKEN_string_literal) string_literal.type = TOKEN_invalid;
                            
                            eat_whitespace_and_comments_raw(context);
                        }
                        
                        expect_token_raw(context, &pragma_comment_directive, TOKEN_closed_paren, "Expected a ')' after '#pragma comment(<comment-type>, \"<comment>\"'.");
                        
                        struct string pragma_comment_directive_string = token_get_string(&pragma_comment_directive);
                        struct string string_literal_string = token_get_string(&string_literal);
                        
                        if(string_match(pragma_comment_directive_string, string("lib"))){
                            
                            // e.g.: #pragma comment(lib, "Shell32.lib")
                            
                            // peek_token_eat_raw(context, pragma_comment_directive, TOKEN_comma, "Expected a ',' after '#pragma comment(lib'.")
                            if(string_literal.type == TOKEN_invalid){
                                report_error(context, &pragma_comment_directive, "Expected a comment argument for #pragma comment(lib, \"<comment-argument>\").");
                            }else{
                                struct string library = strip_prefix_and_quotes(token_get_string(&string_literal));
                                
                                if(!string_match(get_file_extension(library), string(".lib"))){
                                    library = string_concatenate(context->arena, library, string(".lib"));
                                }
                                
                                static struct ticket_spinlock pragma_comment_lib_spinlock = {0};
                                ticket_spinlock_lock(&pragma_comment_lib_spinlock);
                                
                                add_specified_library(context->arena, library, push_token_copy(context->arena, pragma_comment_directive));
                                
                                ticket_spinlock_unlock(&pragma_comment_lib_spinlock);
                            }
                            
                        }else if(string_match(pragma_comment_directive_string, string("linker"))){
                            
                            if(string_literal.type == TOKEN_invalid){
                                report_error(context, &pragma_comment_directive, "Expected a comment argument for #pragma comment(linker, \"<comment-argument>\").");
                            }else{
                                struct string linker_line = strip_prefix_and_quotes(string_literal_string);
                                eat_whitespaces(&linker_line);
                                
                                struct string linker_switch = eat_until_char(&linker_line, ':', /*eat_delimiter*/1);
                                if(!string_match_case_insensitive(linker_switch, string("/ALTERNATENAME:"))){
                                    report_warning(context, WARNING_unsupported_pragma, &string_literal, "Unsupported linker switch %.*s ignored.", linker_switch.size, linker_switch.data);
                                }else{
                                    eat_whitespaces(&linker_line);
                                    
                                    struct atom identifier = atom_for_string(eat_identifier(&linker_line));
                                    if(!linker_line.size || linker_line.data[0] != '='){
                                        report_error(context, &string_literal, "Could not find '=' after '%.*s' in /ALTERNATENAME linker switch.", identifier.size, identifier.data);
                                    }else{
                                        string_eat_front(&linker_line, 1);
                                        
                                        struct atom alias = atom_for_string(eat_identifier(&linker_line));
                                        if(linker_line.size){
                                            report_warning(context, WARNING_unsupported_pragma, &string_literal, "Junk '%.*s' after linker switch %.*s%.*s=%.*s ignored.", linker_line.size, linker_line.data, linker_switch.size, linker_switch.data, identifier.size, identifier.data, alias.size, alias.data);
                                        }
                                        
                                        static struct ticket_spinlock pragma_comment_linker_spinlock = {0};
                                        ticket_spinlock_lock(&pragma_comment_linker_spinlock);
                                        
                                        struct alternate_name *name = globals.alternate_names.first;
                                        for(; name; name = name->next){
                                            if(atoms_match(name->source, identifier) && atoms_match(name->destination, alias)){
                                                break;
                                            }
                                        }
                                        
                                        if(!name){
                                            name = push_struct(context->arena, struct alternate_name);
                                            name->token = push_token_copy(context->arena, string_literal);
                                            name->source = identifier;
                                            name->destination = alias;
                                            
                                            sll_push_back(globals.alternate_names, name);
                                        }
                                        
                                        ticket_spinlock_unlock(&pragma_comment_linker_spinlock);
                                    }
                                }
                            }
                        }else{
                            report_warning(context, WARNING_unsupported_pragma, &pragma_directive, "Unsupported '#pragma comment(%.*s, ...)' ignored.", pragma_comment_directive.size, pragma_comment_directive.data);
                        }
                    }else if(atoms_match(pragma_directive.atom, globals.pragma_compilation_unit)){
                        // 
                        // #pragma compilation_unit("cfile.c")
                        // 
                        
                        eat_whitespace_and_comments_raw(context);
                        expect_token_raw(context, &pragma_directive, TOKEN_open_paren, "Expected a '(' after '#pragma compilation_unit'.");
                        
                        eat_whitespace_and_comments_raw(context);
                        struct token string_literal = expect_token_raw(context, &pragma_directive, TOKEN_string_literal, "Expected a string literal after '#pragma compilation_unit('.");
                        
                        eat_whitespace_and_comments_raw(context);
                        expect_token_raw(context, &pragma_directive, TOKEN_closed_paren, "Expected a ')' after '#pragma compilation_unit(\"<.c>\"'.");
                        
                        if(string_literal.type == TOKEN_string_literal){
                            struct string c_file = strip_prefix_and_quotes(token_get_string(&string_literal));
                            
                            struct file *parent_file = globals.file_table.data[token_get_file_index(current_compilation_unit, &string_literal)];
                            struct string path = strip_file_name(string_from_cstring(parent_file->absolute_file_path));
                            struct string absolute_file_path = canonicalize_slashes(concatenate_file_paths(&context->scratch, path, c_file));
                            
                            static struct ticket_spinlock pragma_compilation_unit_spinlock = {0};
                            ticket_spinlock_lock(&pragma_compilation_unit_spinlock);
                            
                            int found = 0;
                            for(struct string_list_node *list_node = globals.pragma_compilation_units.list.first; list_node; list_node = list_node->next){
                                if(string_match_case_insensitive(list_node->string, absolute_file_path)){
                                    found = 1;
                                    break;
                                }
                            }
                            
                            if(!found){
                                
                                struct os_file dummy = os_load_file((char *)absolute_file_path.data, 0, 0);
                                if(dummy.file_does_not_exist){
                                    report_error(context, &pragma_directive, "File '%.*s' does not exist.", absolute_file_path.size, absolute_file_path.data);
                                }else{
                                    string_list_postfix(&globals.pragma_compilation_units, context->arena, absolute_file_path); // @note: This copies.
                                    
                                    // 
                                    // Allocate a new compilation unit.
                                    // @cleanup: Maybe I should make this a routine at this point...
                                    // 
                                    struct compilation_unit *compilation_unit = push_struct(context->arena, struct compilation_unit);
                                    compilation_unit->index = globals.compilation_units.last->index + 1; // @note: we are in a spinlock, so probably fine to access it like this!
                                    compilation_unit->static_declaration_table = ast_table_create(128);
                                    compilation_unit->static_sleeper_table = sleeper_table_create(1 << 8);
                                    compilation_unit->is_token_static_table.capacity = 0x100;
                                    compilation_unit->is_token_static_table.size = 0;
                                    compilation_unit->is_token_static_table.data = push_data(context->arena, struct is_token_static, 0x100);
                                    
                                    globals.compilation_units.last->next = compilation_unit;
                                    globals.compilation_units.last = compilation_unit;
                                    
                                    
                                    // 
                                    // This feels somewhat dumb.
                                    // 
                                    struct work_tokenize_file *work = push_struct(context->arena, struct work_tokenize_file);
                                    work->absolute_file_path = push_zero_terminated_string_copy(context->arena, absolute_file_path);
                                    work->file_size = dummy.size;
                                    work->compilation_unit = compilation_unit;
                                    
                                    struct work_queue_entry *work_entry = push_struct(context->arena, struct work_queue_entry);
                                    work_entry->data  = work;
                                    work_queue_add(&globals.work_queue_tokenize_files, work_entry);
                                }
                            }
                            
                            ticket_spinlock_unlock(&pragma_compilation_unit_spinlock);
                        }
                        
                    }else{
                        while(!peek_token_raw(context, TOKEN_newline)){
                            next_token_raw(context);
                        }
                        
                        report_warning(context, WARNING_unsupported_pragma, &pragma_directive, "Unsupported pragma ignored.");
                    }
                    
                }break;
                case DIRECTIVE_line:{
                    report_warning(context, WARNING_unsupported_pragma, &directive, "#line currently not supported.");
                }break;
            }
            
            // We get here for any active directive. Report on junk!
            eat_whitespace_and_comments_raw(context);
            if(!peek_token_raw(context, TOKEN_newline)){
                report_warning(context, WARNING_junk_after_directive, push_token_copy(&context->scratch, get_current_token_raw(context)), "Junk after '#%.*s'.", directive_string.size, directive_string.data);
            }
            
            while(!peek_token_raw(context, TOKEN_newline)){
                next_token_raw(context);
            }
            
            if(static_if_stack.first && !static_if_stack.first->is_true){
                
                jump_because_a_postponed_static_if_was_disabled_and_we_should_search_for_the_next_directive:;
                
                // 
                // If we are in a disabled static if, we search for a newline into hash.
                // 
                
                while(true){
                    struct include_stack_node *include_stack_node = &context->include_stack.nodes[context->include_stack.size-1];
                    struct raw_token_array tokens = include_stack_node->tokens;
                    
                    smm offset = include_stack_node->offset;
                    
                    for(smm token_index = include_stack_node->at; token_index < tokens.size; offset += tokens.data[token_index].size, token_index++){
                        struct raw_token *raw_token = &tokens.data[token_index];
                        
                        if(raw_token->type == TOKEN_hash && got_newline){
                            include_stack_node->at = token_index + 1;
                            include_stack_node->offset = offset + raw_token->size;
                            
                            goto handle_directive;
                        }
                        
                        if(raw_token->type == TOKEN_whitespace) continue;
                        if(raw_token->type == TOKEN_newline){
                            got_newline = true;
                        }else{
                            got_newline = false;
                        }
                    }
                    
                    context->include_stack.size -= 1;
                    
                    if(context->include_stack.size == 0){
                        goto double_break;
                    }
                }
            }
        }
    }
    
    double_break:;
    
    // :newline_at_the_end_of_the_file
    assert(context->error || !have_postponed_directive);
    
    if(static_if_stack.first){
        struct token *token = static_if_stack.first->token;
        report_error(context, token, "'#%.*s' without matching '#endif'.", token->size, token->data);
    }
    
    if(define_parsing_stack_size != 0){
        struct define_parsing_stack *stack_node = &define_parsing_stack[0];
        report_error(context, stack_node->parameter_token_start, "Function-like define is missing ')' at the end of its parameter list.");
    }
    
    end:;
    
    return (struct token_array){ .data = emitted_token_buffer, .size = push_data(&context->emit_arena, struct token, 0) - emitted_token_buffer};
}

