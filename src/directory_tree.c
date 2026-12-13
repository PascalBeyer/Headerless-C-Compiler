
struct directory_node{
    struct directory_node *parent;
    
    char *name;
    struct string absolute_file_path;
    HANDLE directory_handle;
    
    int is_system_include_directory;
    
    struct directory_entry_table{
        struct directory_entry{
            struct atom name;
            union{
                struct file *file;
                struct directory_node *sub_directory;
            };
        } *data;
        
        smm capacity;
        smm count;
    } file_entries, sub_directories;
    
    u32 is_populated;
    u32 populate_claim;
};

func u64 directory_name_hash(struct string name){
#if _WIN32
    // Match the case-insensitive behavior of the Windows filesystem.
    u64 hash = 5381;
    for(smm index = 0; index < name.size; index++){
        u8 c = name.data[index];
        if(c >= 'A' && c <= 'Z') c += 'a' - 'A';
        hash = (hash << 5) + hash + c;
    }
    return hash;
#else
    return string_djb2_hash(name);
#endif
}

func b32 directory_name_match(struct atom a, struct atom b){
#if _WIN32
    if(a.string_hash != b.string_hash) return 0;
    if(a.size != b.size) return 0;
    
    for(u32 i = 0; i < a.size; i++){
        if((a.data[i] | 32) != (b.data[i] | 32)) return false;
    }
    
    return true;
#else
    return atoms_match(a, b);
#endif
}

static struct directory_entry *directory_entry_table_get_or_insert(struct context *context, struct directory_entry_table *table, struct atom atom){
    if(table->capacity == 0){
        table->capacity = 8;
        table->data = push_uninitialized_data(context->arena, struct directory_entry, table->capacity);
    }
    
    if(2 * table->count + 1 > table->capacity){
        smm new_capacity = 2 * max_of(table->capacity, 8);
        struct directory_entry *new_data = push_uninitialized_data(context->arena, struct directory_entry, new_capacity);
        for(smm old_index = 0; old_index < table->capacity; old_index++){
            struct directory_entry *old = &table->data[old_index];
            if(!old->name.data) continue;
            
            smm hash = old->name.string_hash;
            for(smm probe = 0; probe < new_capacity; probe++){
                smm index = (hash + probe) & (new_capacity - 1);
                if(!new_data[index].name.data){
                    new_data[index] = *old;
                    break;
                }
            }
        }
        
        table->data = new_data;
        table->capacity = new_capacity;
    }
    
    for(smm probe = 0; probe < table->capacity; probe++){
        smm index = (atom.string_hash + probe) & (table->capacity - 1);
        struct directory_entry *entry = &table->data[index];
        
        if(!entry->name.data){
            entry->name = atom;
            table->count += 1;
            return entry;
        }
        
        if(directory_name_match(entry->name, atom)) return entry;
    }
    
    assert(false);
}

static void populate_directory(struct context *context, struct directory_node *directory, struct token *site){
    
    directory->file_entries.data = push_uninitialized_data(context->arena, struct directory_entry, 32);
    directory->file_entries.capacity = 32;
    
    int failure = 0;
    
#if _WIN32
    HANDLE DirectoryHandle = INVALID_HANDLE_VALUE;
    
    if(!directory->parent){
        char Buffer[0x100];
        u32 BufferLength = GetLogicalDriveStringsA(sizeof(Buffer), Buffer);
        for(smm Offset = 0; Offset < BufferLength; ){
            char *DriveString = Buffer + Offset;
            smm Length = cstring_length(DriveString);
            Offset += Length + 1;
            
            struct directory_entry_table *table = &directory->sub_directories;
            
            u8 *CopiedName = push_uninitialized_data(context->arena, u8, Length+1);
            memcpy(CopiedName, DriveString, Length);
            
            struct string name_string = create_string(CopiedName, Length);
            struct atom atom = {
                .data = CopiedName,
                .size = (u32)Length,
                .string_hash = (u32)directory_name_hash(name_string),
            };
            
            struct directory_entry *entry = directory_entry_table_get_or_insert(context, table, atom);
            
            if(!entry->sub_directory){
                struct directory_node *child = push_struct(context->arena, struct directory_node);
                child->name = (char *)CopiedName;
                child->absolute_file_path = name_string;
                child->parent = directory;
                child->is_system_include_directory = directory->is_system_include_directory;
                
                child->sub_directories.data = push_uninitialized_data(context->arena, struct directory_entry, 8);
                child->sub_directories.capacity = 8;
                
                entry->sub_directory = child;
            }
        }
        return;
    }else{
        if(directory->parent->directory_handle){
            DirectoryHandle = OpenHandleInDirectory(directory->parent->directory_handle, directory->name, /*FILE_LIST_DIRECTORY*/1 | /*FILE_TRAVERSE*/0x20 | /*SYNCHRONIZE*/0x100000, /*FILE_DIRECTORY_FILE*/1 | /*FILE_SYNCHRONOUS_IO_NONALERT*/0x20 | /*FILE_OPEN_FOR_BACKUP_INTENT*/0x4000);
        }else{
            DirectoryHandle = CreateFileA((char *)directory->absolute_file_path.data, /*FILE_LIST_DIRECTORY*/1, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, null, OPEN_EXISTING, /*FILE_FLAG_BACKUP_SEMANTICS*/0x02000000, null);
        }
    }
    
    if(DirectoryHandle != INVALID_HANDLE_VALUE){
        directory->directory_handle = DirectoryHandle;
    }else failure = 1;
#else
    int directory_handle = -1;
    if(!directory->parent){
        directory_handle = open("/", O_RDONLY | O_DIRECTORY | O_CLOEXEC);
    }else{
        if(directory->parent->directory_handle){
            directory_handle = openat(directory->parent->directory_handle, directory->name, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
        }else{
            directory_handle = open((char *)directory->absolute_file_path.data, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
        }
    }
    
    if(directory_handle != -1){
        directory->directory_handle = directory_handle;
    }else failure = 1;
#endif
    
    if(failure){
        report_error(context, site, "Could not open directory '%.*s'.", directory->absolute_file_path.size, directory->absolute_file_path.data);
        return;
    }
    
    struct temporary_memory temp = begin_temporary_memory(&context->scratch);
    
    u32 buffer_size = kilo_bytes(16);
    u8 *buffer = push_struct_(&context->scratch, buffer_size, 8); // Must be aligned to 8.
    
    u8 FirstTime = 1;
    
    while(true){
        
#if _WIN32
        IO_STATUS_BLOCK IoStatusBlock = {0};
        NTSTATUS Status = NtQueryDirectoryFile(DirectoryHandle, /*Event*/null, /*ApcRoutine*/null, /*ApcContext*/null, &IoStatusBlock, buffer, (u32)buffer_size, /*FileFullDirectoryInformation*/2, /*ReturnSingleEntry*/0, /*FileName*/null, FirstTime);
        
        // "NtQueryDirectoryFile must be called at least twice to enumerate the contents of an entire directory."
        if(Status == /*STATUS_NO_MORE_FILES*/0x80000006L) break;
        
        u64 Length = IoStatusBlock.Information;
#else
        long bytes_read = syscall(SYS_getdents64, directory_handle, buffer, buffer_size);
        if(bytes_read <= 0) break;
        
        u64 Length = bytes_read;
#endif
        
        for(u64 Offset = 0; Offset < Length;){
#if _WIN32
            FILE_FULL_DIR_INFORMATION *FileInformation = (FILE_FULL_DIR_INFORMATION *)(buffer + Offset);
            
            char Name[1024];
            int NameLength = WideCharToMultiByte(/*CP_ACP*/0, 0, FileInformation->FileName, FileInformation->FileNameLength / sizeof(wchar_t), Name, sizeof(Name) - 1, null, null);
            Name[NameLength] = 0;
            
            b32 IsDirectory = (FileInformation->FileAttributes & /*FILE_ATTRIBUTE_DIRECTORY*/0x10) != 0;
#else
            struct dirent64{
                u64 d_ino;
                s64 d_off;
                unsigned short d_reclen;
                unsigned char d_type;
                char d_name[];
            } *dirent_entry = (struct dirent64 *)(buffer + Offset);
            Offset += dirent_entry->d_reclen;
            
            char *Name = dirent_entry->d_name;
            smm NameLength = cstring_length(Name);
            
            b32 IsDirectory;
            if(dirent_entry->d_type == DT_DIR){
                IsDirectory = true;
            }else if(dirent_entry->d_type == DT_REG){
                IsDirectory = false;
            }else{
                // DT_UNKNOWN or DT_LNK: ask the kernel (following symlinks).
                struct stat file_info;
                IsDirectory = (fstatat(directory_handle, Name, &file_info, 0) == 0) && S_ISDIR(file_info.st_mode);
            }
#endif
            
            struct directory_entry_table *table = IsDirectory ? &directory->sub_directories : &directory->file_entries;
            
            u8 *CopiedName = push_uninitialized_data(context->arena, u8, NameLength+1);
            memcpy(CopiedName, Name, NameLength);
            
            struct string name_string = create_string(CopiedName, NameLength);
            struct atom atom = {
                .data = CopiedName,
                .size = (u32)NameLength,
                .string_hash = (u32)directory_name_hash(name_string),
            };
            
            struct directory_entry *entry = directory_entry_table_get_or_insert(context, table, atom);
            
            if(IsDirectory){
                if(string_match(name_string, string("."))){
                    entry->sub_directory = directory;
                }else if(string_match(name_string, string(".."))){
#if _WIN32
                    if(directory->parent == globals.root_directory){
                        entry->sub_directory = directory; /* C:\.. = C:\ */
                    }else{
                        entry->sub_directory = directory->parent;
                    }
#else
                    if(directory->parent){
                        entry->sub_directory = directory->parent;
                    }else{
                        entry->sub_directory = directory; // /.. = /
                    }
#endif               
                    entry->sub_directory = directory->parent;
                }else if(!entry->sub_directory){
                    struct directory_node *child = push_struct(context->arena, struct directory_node);
                    child->name = (char *)CopiedName;
                    child->absolute_file_path = concatenate_file_paths(context->arena, directory->absolute_file_path, name_string);
                    child->parent = directory;
                    child->is_system_include_directory = directory->is_system_include_directory;
                    
                    child->sub_directories.data = push_uninitialized_data(context->arena, struct directory_entry, 8);
                    child->sub_directories.capacity = 8;
                    
                    entry->sub_directory = child;
                }
            }
            
#if _WIN32
            if(!FileInformation->NextEntryOffset) break;
            Offset += FileInformation->NextEntryOffset;
#endif
        }
        
        if(FirstTime){
            FirstTime = 0;
        }else{
            push_struct_(&context->scratch, buffer_size, 8);
            buffer_size *= 2;
        }
    }
    
    end_temporary_memory(temp);
}

static struct file *directory_tree_load_file(struct context *context, struct directory_node *directory, struct string file_name, struct token *site){
    struct string absolute_file_path = concatenate_file_paths(context->arena, directory->absolute_file_path, file_name);
    char *cfile_name = (char *)strip_file_path(absolute_file_path).data;
    
    u64 buffer_size = kilo_bytes(64);
    u64 buffer_at = 0;
    u8 *buffer = push_uninitialized_data(context->arena, u8, buffer_size);
    
    int failure = 0;
    
#if _WIN32
    HANDLE FileHandle = 0;
    
    if(directory->directory_handle){
        FileHandle = OpenHandleInDirectory(directory->directory_handle, cfile_name, /*FILE_READ_DATA*/1 | /*SYNCHRONIZE*/0x100000, /*FILE_NON_DIRECTORY_FILE*/0x40 | /*FILE_SYNCHRONOUS_IO_NONALERT*/0x20);
    }else{
        FileHandle = CreateFileA((char *)absolute_file_path.data, GENERIC_READ, FILE_SHARE_READ, null, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, null);
    }
    
    if(FileHandle == INVALID_HANDLE_VALUE) failure = 1;
    
    while(true){
        u64 bytes_left = (buffer_size - buffer_at);
        DWORD bytes_read = 0;
        DWORD to_read = (u32)min_of(bytes_left, 0x40000000);
        
        BOOL ReadFileSuccess = ReadFile(FileHandle, buffer + buffer_at, to_read, &bytes_read, null);
        buffer_at += bytes_read;
        
        if(!ReadFileSuccess || (bytes_read < to_read)) break;
        
        if(buffer_at == buffer_size){
            push_uninitialized_data(context->arena, u8, buffer_size);
            buffer_size *= 2;
        }
    }
    
    CloseHandle(FileHandle);
#else
    int file_descriptor = -1;
    if(directory->directory_handle){
        file_descriptor = openat(directory->directory_handle, cfile_name, O_RDONLY | O_CLOEXEC);
    }else{
        file_descriptor = open((char *)absolute_file_path.data, O_RDONLY | O_CLOEXEC);
    }
    
    if(file_descriptor == -1) failure = 1;
    
    while(true){
        u64 bytes_left = (buffer_size - buffer_at);
        ssize_t bytes_read = read(file_descriptor, buffer + buffer_at, bytes_left);
        if(bytes_read < 0){
            if(errno == EINTR) continue;
            break;
        }
        if(bytes_read == 0) break; // EOF
        
        buffer_at += bytes_read;
        if((u64)bytes_read < bytes_left) break;
        
        if(buffer_at == buffer_size){
            push_uninitialized_data(context->arena, u8, buffer_size);
            buffer_size *= 2;
        }
    }
    
    close(file_descriptor);
#endif
    
    if(failure){
        report_error(context, site, "Could not open file '%.*s'.", absolute_file_path.size, absolute_file_path.data);
        return null;
    }
    
    u64 file_size = buffer_at;
    context->arena->current = buffer + buffer_at;
    u8 *padding = push_data(context->arena, u8, 128);
    padding[0] = '\n';
    padding[1] = '\n';
    padding[2] = '\n';
    
    struct string file_contents = {
        .data = buffer,
        .size = file_size + 3,
    };
    
    // 
    // BOM (Byte Order Mark) handling.
    // 
    if(buffer[0] == 0xEF && buffer[1] == 0xBB && buffer[2] == 0xBF){
        // UTF8-BOM
        file_contents.data += 3;
        file_contents.size -= 3;
    }else if((buffer[0] == 0xEF && buffer[1] == 0xFF) || (buffer[0] == 0xFF && buffer[1] == 0xFE)){
        // Big Endian UTF16
        report_error(context, 0, "Error: File '%.*s' starts with a UTF-16 Byte Order Mark. UTF-16 source files are not supported at this point.", absolute_file_path.size, absolute_file_path.data);
    }
    
    struct file *file = push_struct(context->arena, struct file);
    file->absolute_file_path = absolute_file_path;
    file->contents  = file_contents;
    file->tokens    = tokenize_raw(context, file_contents);
    file->directory = directory;
    file->os_file.memory = buffer;
    file->os_file.size = file_size;
    file->is_system_include = directory->is_system_include_directory;
    
    // Add the file to the global array.
    s64 file_index = atomic_postincrement(&globals.files.size);
    while(1){
        smm capacity = atomic_load(smm, globals.files.capacity);
        if(file_index < capacity){
            globals.files.data[file_index] = file;
            break;
        }else if(file_index == capacity){
            // We should grow!
            smm new_capacity = capacity * 2;
            struct file **new_data = push_data(context->arena, struct file *, new_capacity);
            for(smm index = 0; index < capacity; ){
                struct file *copy = atomic_load(struct file *, globals.files.data[index]);
                if(!copy) continue; // Someone did not fill in the file yet, but already allocated their index.
                
                new_data[index] = copy;
                index++;
            }
            
            atomic_store(struct file **, globals.files.data,     new_data);
            atomic_store(smm, globals.files.capacity, new_capacity);
        }else{
            while(atomic_load(smm, globals.files.capacity) < file_index) _mm_pause();
        }
    }
    
    return file;
}

static struct file *try_to_resolve_include_in_directory_tree(struct context *context, struct directory_node *directory, struct string include_string, struct token *site){
    // 
    // Walk the include string one component at a time.
    // 
    
    while(true){
        struct string component = eat_until_char(&include_string, '/', /*eat_delimiter*/false);
        while(include_string.size && include_string.data[0] == '/') string_eat_front(&include_string, 1);
        
        int is_last_component = include_string.size == 0;
        
        // 
        // Ensure 'directory' is populated. @cleanup: In the future we should maybe allow a directory lookup in non-populated directory.
        // 
        
        struct atom atom = {
            .data = component.data,
            .size = (u32)component.size,
            .string_hash = (u32)directory_name_hash(component),
        };
        
        if(!directory->is_populated){
            
            if(!is_last_component){
                struct directory_entry_table *table = &directory->sub_directories;
                
                struct directory_entry *entry = null;
                
                for(smm table_index = 0; table_index < table->capacity; table_index++){
                    smm index = (atom.string_hash + table_index) & (table->capacity - 1);
                    if(!table->data[index].name.data){
                        break;
                    }
                    
                    if(directory_name_match(table->data[index].name, atom)){
                        entry = &table->data[index];
                        break;
                    }
                }
                
                if(entry != 0){
                    directory = entry->sub_directory;
                    continue;
                }
            }
            
            if(atomic_compare_and_swap_u32(&directory->populate_claim, 1, 0) == 0){
                // We are the first one and should populate the directory.
                populate_directory(context, directory, site);
                atomic_store(u32, directory->is_populated, 1);
            }else{
                // We are not the thread that is supposed to populate.
                // Just spinn until it is populated.
                while(!atomic_load(u32, directory->is_populated)) _mm_pause();
            }
        }
        
        struct directory_entry_table *table = is_last_component ? &directory->file_entries : &directory->sub_directories;
        
        struct directory_entry *entry = null;
        
        for(smm table_index = 0; table_index < table->capacity; table_index++){
            smm index = (atom.string_hash + table_index) & (table->capacity - 1);
            if(!table->data[index].name.data){
                return null;
            }
            
            if(directory_name_match(table->data[index].name, atom)){
                entry = &table->data[index];
                break;
            }
        }
        
        if(is_last_component){
            if((s64)entry->file > 0) return entry->file;
            
            if(atomic_compare_and_swap_u64((u64 *)&entry->file, (u64)-1, 0) == 0){
                // We are the first one and should load the file.
                struct file *file = directory_tree_load_file(context, directory, component, site);
                atomic_store(struct file *, entry->file, file);
                return file;
            }else{
                // Someone else is loading the file, wait until they are done.
                while((s64)entry->file == -1) _mm_pause();
                return entry->file;
            }
        }else{
            directory = entry->sub_directory;
        }
    }
}

static struct file *get_or_load_file_for_include_string(struct context *context, struct directory_node *parent_directory, struct string include_string, int is_system_include, struct token *site){
    
    if(path_is_absolute(include_string)){
        parent_directory = globals.root_directory;
#ifndef _WIN32
        string_eat_front(&include_string, 1);
#endif
    }
    
    if(!is_system_include){
        struct file *file = try_to_resolve_include_in_directory_tree(context, parent_directory, include_string, site);
        if(file) return file;
    }
    
    for(smm index = 0; index < globals.include_directory_roots.count; index++){
        struct directory_node *system_include_directory = globals.include_directory_roots.data[index];
        struct file *file = try_to_resolve_include_in_directory_tree(context, system_include_directory, include_string, site);
        if(file) return file;
    }
    
    return null;
}

static struct directory_node *get_directory_node_for_file_path(struct context *context, struct string file_path){
    
    // 
    // Walk the file_path and add directories, but do not populate them.
    // 
    
    struct directory_node *directory = globals.root_directory;
    
    while(file_path.size){
        struct string component = eat_until_char(&file_path, '/', /*eat_delimiter*/false);
        if(file_path.size) string_eat_front(&file_path, 1);
        
        if(!component.size) continue;
        if(string_match(component, string("."))) continue;
        if(string_match(component, string(".."))){
            if(directory->parent) directory = directory->parent;
            continue;
        }
        
        struct directory_entry_table *table = &directory->sub_directories;
        
        struct string name = component;
        struct atom atom = {
            .data = component.data,
            .size = (u32)component.size,
            .string_hash = (u32)directory_name_hash(component),
        };
        
        struct directory_entry *entry = directory_entry_table_get_or_insert(context, table, atom);
        if(!entry->sub_directory){
            struct directory_node *child = push_struct(context->arena, struct directory_node);
            child->name = (char *)push_zero_terminated_string_copy(context->arena, name).data;
#if _WIN32
            if(directory == globals.root_directory){
                child->absolute_file_path = name;
            }else{
                child->absolute_file_path = concatenate_file_paths(context->arena, directory->absolute_file_path, name);
            }
#else
            child->absolute_file_path = concatenate_file_paths(context->arena, directory->absolute_file_path, name);
#endif
            child->parent = directory;
            
            child->sub_directories.data = push_uninitialized_data(context->arena, struct directory_entry, 8);
            child->sub_directories.capacity = 8;
            
            entry->sub_directory = child;
        }
        
        directory = entry->sub_directory;
    }
    
    return directory;
}
