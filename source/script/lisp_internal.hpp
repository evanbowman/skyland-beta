////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2023 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////


#pragma once

#include "debug.hpp"
#include "lisp.hpp"


namespace lisp
{


using LocalVariableOffset = std::pair<u8, u8>;

Optional<LocalVariableOffset> __find_local(const char* intern_str);
Value* __get_local(LocalVariableOffset off);


Value* get_var_stable(const char* intern_str);


bool is_boolean_true(Value* val);


Value* make_bytecode_function(Value* bytecode);
Value* make_symtab_symbol(int index);
const char* load_from_symtab(int offset);
static constexpr const u32 symtab_stride = 32;
u16 external_symtab_count();


void lexical_frame_push();
void lexical_frame_pop();
void lexical_frame_store(Value* kvp);

Value*& lexical_bindings_ref();
u16& arguments_break_loc_ref();
u8& argc_ref();

NativeInterface::LookupResult __load_builtin(const char* name);
const char* nameof(Function::CPP_Impl impl);


void gc_safepoint();
void push_callstack(Value* function);
void pop_callstack();


bool is_strict_mode();


const char* repr_arg_type(u8 sig_type);


Value*& get_bytecode_buffer();


void collect_value(Value* value);


Optional<u16> get_symtab_index(Symbol& sym);
Optional<u16> get_symtab_index(const char* string);


// Parses the digits of an argument reference symbol, e.g. the "12" in $12 or
// $V12. Fails unless str is one or more decimal digits.
inline bool parse_arg_index(const char* str, int& out)
{
    if (*str == '\0') {
        return false;
    }
    int result = 0;
    for (; *str not_eq '\0'; ++str) {
        if (*str < '0' or *str > '9' or result > 9999) {
            return false;
        }
        result = result * 10 + (*str - '0');
    }
    out = result;
    return true;
}


} // namespace lisp
