#
# Copyright 2019 Stewart Smith
#
# Permission is hereby granted, free of charge, to any person
# obtaining a copy of this software and associated documentation files
# (the "Software"), to deal in the Software without restriction,
# including without limitation the rights to use, copy, modify, merge,
# publish, distribute, sublicense, and/or sell copies of the Software,
# and to permit persons to whom the Software is furnished to do so,
# subject to the following conditions:
#
# The above copyright notice and this permission notice shall be
# included in all copies or substantial portions of the Software.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
# EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
# MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
# NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
# BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
# ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
# CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
# SOFTWARE.
#

#
# gdbinit Documentation:
# - User-defined commands:
#   https://sourceware.org/gdb/current/onlinedocs/gdb/Define.html
# - User-defined command hooks:
#   https://sourceware.org/gdb/current/onlinedocs/gdb/Hooks.html#Hooks
#

set pagination on

# Log gdb output (gdb.log in working dir)
set logging file gdb.log
#set logging overwrite on   # if off, appends
set logging on

# Log commands
#
# NOTE(sdsmith): this will produce a _ton_ of output if running as part of
# editor integration that polls. Every command you enter will also be echoed
# back to you prefixed witha a "+". Be aware...
#set trace-commands on

# Save command history
set history save on
set history size 10000
set history remove-duplicates 1
set history filename ~/.gdb_history

# Display instructions in Intel format
set disassembly-flavor intel

# Print settings: https://ftp.gnu.org/old-gnu/Manuals/gdb/html_node/gdb_57.html
# Readable structure prints
set print pretty on
# When displaying a pointer to an object, identify the actual (derived) type of the object rather than the declared type, using the virtual function table.
set print object on
# Demangle C++ symbols
set print demangle on
# Print C++ names in their source form rather than their mangled form, even in assembler code printouts such as instruction disassemblies. The default is off.
set print asm-demangle on
# Allow GDB to choose a decoding style by inspecting your program.
set demangle-style auto

set python print-stack full

# Use debuginfod
set debuginfod enabled on

# gdb to auto-download debuginfo when available
set debuginfod enabled off

# Skip STL files
skip file allocator.h
skip file auto_ptr.h
skip file basic_string.h
skip file basic_string.tcc
skip file move.h
skip file range_access.h
skip file shared_ptr.h
skip file shared_ptr_base.h
skip file stl_deque.h
skip file stl_iterator.h
skip file stl_tree.h
skip file stl_vector.h
skip file unique_ptr.h
skip file stl_bvector.h

# Skip type_safe files
skip file strong_typedef.hpp

# Skip Google Test files
skip file gtest.h
skip file gtest-message.h
skip file gtest-port.h

# Skip MODS files
skip file strong_typedef_helper.h
skip file memtypes.h
skip file rc.h

# Thread debugging path
add-auto-load-safe-path /lib64/libthread_db-1.0.so

define hookpost-step
  refresh
end

define hookpost-next
  refresh
end

define hookpost-finish
  refresh
end

# Hook 'stop' executes every time execution stops in the program:
# - before breakpoint commands are run
# - displays are printed
# - the stack frame is printed
define hookpost-stop
  refresh
end

# Pretty printers
python
import sys, os

# DOTFILES is only set under zsh; fall back to the dotfiles checkout for
# bash and IDE-launched gdb.
dotfiles_path = os.getenv("DOTFILES") or os.path.expanduser("~/.dotfiles")
if dotfiles_path:
  print("Adding pretty printers...")

  #### libstdc++ ##############################################################
  print("\tlibstdc++")
  sys.path.insert(0, f'{dotfiles_path}/gdb/printers/stlprettyprinter/python')
  from libstdcxx.v6.printers import register_libstdcxx_printers
  #sys.path.insert(0, '/home/scratch.stewarts_sw/gdb/printers')
  #from stlprettyprinter.python.libstdcxx.v6.printers import register_libstdcxx_printers
  register_libstdcxx_printers(None)

  #### libc++ (LLVM) ##########################################################
  print("\tlibc++")
  sys.path.insert(0, f'{dotfiles_path}/gdb/printers/libcxx-pretty-printers/src')
  from libcxx.v1.printers import register_libcxx_printers
  register_libcxx_printers(None)

  #### type_safe ##############################################################
  print("\ttype_safe")
  # TODO: add type_safe::strong_typedef pretty printers
  # - not tirggering. Try: http://forums.codeblocks.org/index.php?topic=22216.0
  import gdb.printing
  sys.path.insert(0, f'{dotfiles_path}/gdb/printers/type_safe')
  from type_safe_pretty_printer import build_pretty_printer as build_type_safe_printer
  gdb.printing.register_pretty_printer(gdb.current_objfile(), build_type_safe_printer())

  #### glm (glm_pp) ###########################################################
  print("\tglm")
  sys.path.insert(0, f'{dotfiles_path}/gdb/printers/glm')
  import glm_pp

  print("Adding pretty printers... done")
end
