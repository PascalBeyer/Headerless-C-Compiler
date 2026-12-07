
enum error_report_node_kind{
    REPORT_error,
    REPORT_syntax_error,
    REPORT_warning,
};

static u8 warning_enabled[WARNING_count] = {
    [WARNING_compile_time_overflow]               = 1, 
    [WARNING_missing_newline_after_backslash]     = 1, 
    [WARNING_junk_after_directive]                = 1, 
    [WARNING_shadowing_local]                     = 1, 
    [WARNING_shadowing_in_same_scope]             = 1,
    [WARNING_type_mismatch]                       = 1, 
    [WARNING_compile_time_truncation]             = 1, 
    [WARNING_compile_time_multiplication_by_zero] = 1,
    [WARNING_unsigned_negation]                   = 1, 
    [WARNING_unsupported_declspec]                = 1,
    [WARNING_function_alignment]                  = 1, 
    [WARNING_ret_in_asm_block]                    = 1, 
    [WARNING_does_not_declare_anything]           = 1,
    [WARNING_undefined_static_if_operand]         = 1, 
    [WARNING_unsupported_pragma]                  = 1,
    [WARNING_unused_local_variable]               = 1,
    // [WARNING_casting_u64_to_float]                = 1,
    [WARNING_local_variable_only_ever_written]    = 1,
    // [WARNING_function_declared_but_never_defined] = 1,
    // [WARNING_function_defined_but_unreachable]    = 1,
    // [WARNING_unreachable_declaration] = 1,
    [WARNING_incorrect_format_specifier] = 1,
    [WARNING_unknown_format_specifier]  = 1,
    [WARNING_assignment_in_condition] = 1,
    [WARNING_double_specifier] = 1,
    [WARNING_array_of_unknown_size_never_filled_in] = 1,
    
    [WARNING_missing_return] = 1,
    [WARNING_return_in_noreturn_function] = 1,
    [WARNING_redefining_declaration_from_extern_to_static] = 1,
    [WARNING_inline_function_is_implicitly_external] = 1,
    [WARNING_function_is_implicitly_dllimport] = 1,
    [WARNING_incompatible_redefinition_of_macro] = 1,
    
    // [WARNING_undef_on_undefined] = 1,
    // [WARNING_relative_include_is_treated_as_system_include] = 1,
    // [WARNING_extraneous_semicolon] = 1,
    
    [WARNING_reference_to_dllimport_inserts_stub] = 1,
    
    [WARNING_pragma_pack_show] = 1,
    [WARNING_octal_constant_used] = 1,
    [WARNING_comparing_integer_to_pointer] = 1,
    [WARNING_preprocessor_warning] = 1,
    [WARNING_generic_compatible_types] = 1,
};

struct error_report_node{
    struct error_report_node *next;
    
    // used for 'begin_error_report' 'end_error_report' situations.
    // the first error_report_node gives the location for sorting
    struct error_report_node *sub_error; 
    enum error_report_node_kind kind;
    
    enum warning warning_type; // used if its a warning
    
    u32 compilation_unit_index;
    enum compile_stage compile_stage;
    
    struct string error;
    
    struct token *token;
    
    struct token_location_information{
        u32 line;
        u32 column;
        s32 file_index;
    } location;
};

func int error_node_smaller_function(struct error_report_node *it, struct error_report_node *piveot){
    //
    // sort by compilation unit
    //
    if(it->compilation_unit_index < piveot->compilation_unit_index) return true;
    if(it->compilation_unit_index > piveot->compilation_unit_index) return false;
    
    //
    // Then by compile stage
    //
    if(it->compile_stage < piveot->compile_stage) return true;
    if(it->compile_stage > piveot->compile_stage) return false;
    
    enum compile_stage compile_stage = it->compile_stage;
    
    switch(compile_stage){
        case COMPILE_STAGE_tokenize_files:{
            // @hmm: we could have an 'error_index' that we increment every time we emit an error.
            //       but adjusting much for preprocessor errors seems wrong.
            
            // The tokens were copied... Just compare file_index, line and column
            if(it->location.file_index < piveot->location.file_index) return true;
            if(it->location.file_index > piveot->location.file_index) return false;
            
            if(it->location.line < piveot->location.line) return true;
            if(it->location.line > piveot->location.line) return false;
            
            if(it->location.column < piveot->location.column) return true;
            if(it->location.column > piveot->location.column) return false;
            
            // is this impossible?
            return false;
        }break;
        
        case COMPILE_STAGE_parse_global_scope_entries:
        case COMPILE_STAGE_parse_function:
        case COMPILE_STAGE_emit_code:{
            // we know the tokens are in the preprocessed token array of the compilation unit.
            // so we can just sort by _token index_.
            return (smm)it->token < (smm)piveot->token;
        }break;
        invalid_default_case(return false);
    }
}

func void print_one_error_node(struct error_report_node *node){
    // We could have different error styles here!
    
    struct token *token = node->token;
    struct string msg = node->error;
    
    static char *error_kind_string[] = {
        [REPORT_error]        = "Error",
        [REPORT_warning]      = "Warning",
        [REPORT_syntax_error] = "Syntax error",
    };
    assert(node->kind < array_count(error_kind_string));
    
    if(token){
        assert(node->location.line && node->location.column);
        
        struct string str = token_get_string(token);
        if(token->type == TOKEN_embed) str = string("<embeded-data>");
        
        // @note: -1 is okay as we have a special file there that tells us * predefined token * as absolute file path.
        assert(node->location.file_index == -1 || node->location.file_index < array_count(globals.file_table.data));
        
        char *path = globals.file_table.data[node->location.file_index]->absolute_file_path;
        print("%s(%u,%u): %s ", path, node->location.line, node->location.column, error_kind_string[node->kind]);
        
        if(node->warning_type != WARNING_none){
            print("%d ", node->warning_type);
        }
        
        print("at '%.*s': %.*s\n", str.size, str.data, msg.size, msg.data);
    }else{
        print("%.*s\n", msg.size, msg.data); // @cleanup: add warnings and stuff here?
    }
}

func s32 token_get_file_index(struct compilation_unit *compilation_unit, struct token *token){
    if(token->location_index == -1) return -1;
    
    if(token->location_index & 0x80000000){
        u32 macro_expansion_index = token->location_index & 0x7fffffff;
        struct macro_expansion_record *record = &compilation_unit->macro_expansion_records[macro_expansion_index];
        return record->file_index;
    }else{
        struct include_record *record = &compilation_unit->include_records[token->location_index];
        return record->file->file_index;
    }
}

func struct token_location_information get_location_for_token(struct memory_arena *arena, struct compilation_unit *compilation_unit, struct token *token){
    
    struct token_location_information ret = {0};
    
    if(token->location_index == -1){
        ret.file_index = -1;
        ret.column = 1;
        ret.line = 1;
        return ret;
    }
    
    u8 *token_data = token->data;
    
    if(compilation_unit){
        if(token->location_index & 0x80000000){
            u32 macro_expansion_index = token->location_index & 0x7fffffff;
            
            struct macro_expansion_record *record = &compilation_unit->macro_expansion_records[macro_expansion_index];
            ret.file_index = record->file_index;
            token_data = record->expanded_token;
        }else{
            struct include_record *record = &compilation_unit->include_records[token->location_index];
            ret.file_index = record->file->file_index;
        }
    }else{
        // 
        // This pretty much never happens. We should generally know the compilation_unit.
        // The only error report that currently needs this is #pragma comment(lib, "<unknown-lib>").
        // Since, in this case we copy the token and save it for later, but the original token is deleted.
        // 
        for(u64 index = 0; index < array_count(globals.file_table.data); index++){
            struct file *file = globals.file_table.data[index];
            if(!file) continue;
            
            if(file->contents.data <= token_data && token_data < file->contents.data + file->contents.size){
                ret.file_index = file->file_index;
                break;
            }
        }
    }
    
    struct file *file = globals.file_table.data[ret.file_index];
    assert(file->contents.data <= token_data && token_data < file->contents.data + file->contents.size);
    
    if(!file->line_table){
        
        struct string string = {
            .data = file->contents.data,
            .size = file->contents.size,
        };
        
        u8 **line_table = push_struct(arena, u8 *);
        
        *line_table = string.data;
        
        for(smm index = 0; index < string.size; index++){
            if(string.data[index] == '\n'){
                *push_struct(arena, u8 *) = &string.data[index + 1];
            }
        }
        
        *push_struct(arena, u8 *) = string.data + string.size;
        
        file->lines = push_data(arena, u8 *, 0) - line_table;
        file->line_table = line_table;
    }
    
    u64 lines = file->lines;
    u8 **line_table = file->line_table;
    
    u64 min = 0, max = lines-2;
    while(min <= max){
        u64 mid = (min + max) / 2;
        
        if(line_table[mid] <=  token_data && token_data < line_table[mid+1]){
            ret.line = (u32)mid + 1;
            ret.column = (u32)(token_data - line_table[mid]) + 1;
            break;
        }else if(line_table[mid] < token_data){
            min = mid + 1;
        }else{
            max = mid - 1;
        }
    }
    
    return ret;
}


// errors are accumulated in context->error_list and then reported by the main thread
func void push_error_node_to_context(struct context *context, struct token *token, enum error_report_node_kind kind, enum warning warning_type, char *format, va_list va){
    
    assert(token != &globals.invalid_token); // @note: token can be zero!
    
    enum compile_stage stage = globals.compile_stage;
    
    struct error_report_node *node = push_uninitialized_struct(context->arena, struct error_report_node); // @note: No need to zero, 'arena' never has any non-zero bytes.
    node->kind  = kind;
    node->warning_type = warning_type;
    node->compilation_unit_index = 0;
    if(context->current_compilation_unit){
        node->compilation_unit_index = (u32)context->current_compilation_unit->index;
    }
    node->compile_stage = stage;
    
    if(token){
        
        struct compilation_unit *compilation_unit = context->current_compilation_unit;
        
        if(stage == COMPILE_STAGE_tokenize_files){
            // While tokenizing copy the tokens, as they might be temporary.
            struct token *copied_token = push_uninitialized_struct(context->arena, struct token);
            *copied_token = *token;
            
            if(context->rescan_macro_expansion_index){
                copied_token->location_index = context->rescan_macro_expansion_index;
            }
            
            token = copied_token;
        }else{
            
            if(compilation_unit && compilation_unit->tokens.data <= token && token < compilation_unit->tokens.data + compilation_unit->tokens.size){
                // We are fine, this token is part of the current compilation unit.
            }else{
                for(compilation_unit = globals.compilation_units.first; compilation_unit; compilation_unit = compilation_unit->next){
                    if(compilation_unit->tokens.data <= token && token < compilation_unit->tokens.data + compilation_unit->tokens.size){
                        break;
                    }
                }
            }
        }
        
        node->token = token;
        node->location = get_location_for_token(context->arena, compilation_unit, token);
    }
    
    va_list copied_va;
    va_copy(copied_va, va);
    node->error.length = vsnprintf(0, 0, format, copied_va);
    va_end(copied_va);
    
    node->error.data = push_uninitialized_data(context->arena, u8, node->error.length + 1);
    vsnprintf((char *)node->error.data, (int)(node->error.length + 1), format, va);
    node->error.data[node->error.length] = 0;
    
    if(!context->in_error_report){
        sll_push_back(context->error_list, node);
    }else{
        if(!context->current_error_node){
            sll_push_back(context->error_list, node);
        }else{
            context->current_error_node->sub_error = node;
        }
        context->current_error_node = node;
    }
}


func int should_report_warning_for_token(struct context *context, struct token *token){
    
    if(globals.cli_options.report_warnings_in_system_includes || context->in_error_report || !token) return true;
    
    struct compilation_unit *compilation_unit = context->current_compilation_unit;
    
    if(globals.compile_stage != COMPILE_STAGE_tokenize_files){
        // 
        // If the token was generated by a define, we need to figure out the compilation unit,
        // to find the `macro_expansion_record` in `get_location_of_token`.
        // 
        
        if(compilation_unit && compilation_unit->tokens.data <= token && token < compilation_unit->tokens.data + compilation_unit->tokens.size){
            // We are fine, this token is part of the current compilation unit.
        }else{
            for(compilation_unit = globals.compilation_units.first; compilation_unit; compilation_unit = compilation_unit->next){
                if(compilation_unit->tokens.data <= token && token < compilation_unit->tokens.data + compilation_unit->tokens.size){
                    break;
                }
            }
        }
        
        assert(compilation_unit);
    }
    
    s32 file_index = token_get_file_index(compilation_unit, token);
    
    return !globals.file_table.data[file_index]->is_system_include;
}

PRINTLIKE __declspec(noinline) func void report_warning(struct context *context, enum warning warning, struct token *token, char *format, ...){
    if(context->should_exit_statement) return;
    if(context->should_sleep) return;
    if(!warning_enabled[warning]) return;
    
    if(context->warnings_reported > globals.cli_options.warning_limit) return;
    if(!should_report_warning_for_token(context, token)) return;
    
    context->warnings_reported += 1;
    
    va_list va;
    va_start(va, format);
    push_error_node_to_context(context, token, REPORT_warning, warning, format, va);
    va_end(va);
    
#if DEBUG_BREAK_ON_WARNING
    os_debug_break();
#endif
}

func void maybe_set_should_exit_statement(struct context *context){
    if(globals.compile_stage < COMPILE_STAGE_emit_code){
        // We only want to ever exit the statement while parsing.
        // After parsing just emit every error!
        context->should_exit_statement = true;
    }
}

func void begin_error_report(struct context *context){
    assert(!context->in_error_report);
    context->in_error_report = true;
    context->current_error_node = null;
}

func void end_error_report(struct context *context){
    
    assert(context->in_error_report);
    context->in_error_report = false;
    
    if(context->errors_in_this_report){
        context->error = true;
        maybe_set_should_exit_statement(context);
        context->sleep_line = -1;
        // @hmm: this is just _anything_ random that will never wake up.
        //       maybe we should make a designated token
        context->sleep_on = &globals.invalid_token;
        
        context->errors_in_this_report = 0;
    }
}

PRINTLIKE __declspec(noinline) func void report_error(struct context *context, struct token *token, char *format, ...){
    if(context->should_sleep) return;
    if(context->should_exit_statement) return;
    
    if(context->errors_reported < globals.cli_options.error_limit){
        context->errors_reported += 1;
        
        va_list va;
        va_start(va, format);
        push_error_node_to_context(context, token, REPORT_error, WARNING_none, format, va);
        va_end(va);
    }
    
    if(!context->in_error_report){
        context->error = true;
        maybe_set_should_exit_statement(context);
    }else{
        context->errors_in_this_report += 1;
    }
#if DEBUG_BREAK_ON_ERROR
    os_debug_break();
#endif
}

PRINTLIKE __declspec(noinline) func void report_syntax_error(struct context *context, struct token *token, char *format, ...){
    if(context->should_sleep) return;
    if(context->error){
        maybe_set_should_exit_statement(context);
        return; // stop reporting syntax errors after the first one.
    }
    
    if(context->errors_reported < 100){
        context->errors_reported += 1;
        
        va_list va;
        va_start(va, format);
        push_error_node_to_context(context, token, REPORT_syntax_error, WARNING_none, format, va);
        va_end(va);
    }
        
    if(!context->in_error_report){
        context->error = true;
        maybe_set_should_exit_statement(context);
    }else{
        context->errors_in_this_report += 1;
    }
#if DEBUG_BREAK_ON_ERROR
    os_debug_break();
#endif
}


// variant, that cannot return '&context->invalid_token'
func struct token *get_current_token_for_error_report(struct context *context){
    if(context->token_at < 0){
        return context->tokens.data;
    }else if(context->token_at >= context->tokens.amount){
        return context->tokens.data + (context->tokens.amount - 1);
    }else{
        return context->tokens.data + context->token_at;
    }
}

func b32 maybe_report_error_for_stack_exhaustion(struct context *context, char *error){
    u8 *stack_address = &(u8){0};
    if((context->low_stack_address - stack_address) > MAX_STACK_USAGE){
        report_error(context, get_current_token_for_error_report(context), error);
        return true;
    }
    return false;
}

void print_warning_or_error_reports(struct context *context){
    
    //
    // Error reporting, this is the place where we actually print the errors!
    //
    begin_counter(context, print_errors_to_the_console);
    
    // Gather the errors that were reported
    struct {
        struct error_report_node *first;
        struct error_report_node *last;
    } error_list = zero_struct;
    
    u64 total_errors_reported = 0;
    u64 total_warnings_reported = 0;
    
    for(u32 thread_index = 0; thread_index < globals.thread_count; thread_index++){
        
        struct context *thread_context = globals.thread_infos[thread_index].context;
        
        sll_push_back_list(error_list, thread_context->error_list);
        thread_context->error_list.first = thread_context->error_list.last = null;
        
        total_errors_reported += thread_context->errors_reported;
        total_warnings_reported += thread_context->warnings_reported;
        
        thread_context->warnings_reported = 0;
        thread_context->errors_reported = 0;
    }
    
    sll_sort(error_list, &context->scratch, error_node_smaller_function);
    
    if(error_list.first) print("\n");
    
    if(globals.an_error_has_occurred){
        //
        // If there was an error, only report errors. This avoids warning spam, that you have to search through to find the error
        //
        u32 error_reported = false;
        for(struct error_report_node *error_reports = error_list.first; error_reports; error_reports = error_reports->next){
            
            for(struct error_report_node *error = error_reports; error; error = error->sub_error){
                if(error->kind != REPORT_warning){
                    error_reported = true;
                    print_one_error_node(error);
                }
            }
        }
        assert(error_reported);
    }else{
        //
        // If there was no error, all should be warnings, report them!
        //
        for(struct error_report_node *error_reports = error_list.first; error_reports; error_reports = error_reports->next){
            for(struct error_report_node *warning = error_reports; warning; warning = warning->sub_error){
                assert(warning->kind == REPORT_warning);
                print_one_error_node(warning);
            }
        }
    }
    
    end_counter(context, print_errors_to_the_console);
    
    if(total_errors_reported >= globals.cli_options.error_limit){
        print("\n%lld errors reported. Error limit reached. Adjust using `--error_limit=<limit>`.\n", total_errors_reported);
    }
    
    if(!globals.an_error_has_occurred && total_warnings_reported >= globals.cli_options.warning_limit){
        print("\n%lld warnings reported. Warning limit reached. Adjust using `--warning_limit=<limit>`.\n", total_warnings_reported);
    }
    
}
