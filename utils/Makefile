BUILD ?= debug
CC = clang
# NOTE: in_hg.c requires clang (it #errors on non-clang compilers, see its
# compiler guard). An exported CC still overrides this default (make's
# environment-variable precedence), e.g. CC=clang-18 when clang is only on
# PATH under another name.

CFLAGS.debug := -g
CPPFLAGS.debug := -DDEBUG

CFLAGS.release := -O3
CPPFLAGS.release := -DNDEBUG

CFLAGS.profile := $(CFLAGS.release) -fno-omit-frame-pointer
CPPFLAGS.profile := $(CPPFLAGS.release)

CFLAGS += -std=c99
CFLAGS += $(CFLAGS.$(BUILD))
CPPFLAGS += $(CPPFLAGS.$(BUILD))

all :: in_hg

in_hg: in_hg.c
	$(CC) $(CPPFLAGS) $(CFLAGS) $^ -o $@
clean ::
	@rm -f in_hg
