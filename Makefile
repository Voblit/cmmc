CXX ?= g++
CXXFLAGS ?= -std=c++17 -O2 -Wall -Wextra
LDFLAGS ?= -static
PREFIX ?= /usr/local

cmmc: src/main.cpp src/lexer.hpp src/parser.hpp src/codegen.hpp src/runtime.inc
        $(CXX) $(CXXFLAGS) src/main.cpp -o $@ $(LDFLAGS)

test: cmmc
        ./run_tests.sh

install: cmmc
        install -D -m755 cmmc $(DESTDIR)$(PREFIX)/bin/cmmc

clean:
        rm -f cmmc
.PHONY: test install clean
