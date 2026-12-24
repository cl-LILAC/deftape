CC       ?= gcc
PKG_CFG  ?= pkg-config
PW_CFLAGS := $(shell $(PKG_CFG) --cflags libpipewire-0.3 2>/dev/null || echo "-I/usr/include/pipewire-0.3 -I/usr/include/spa-0.2 -D_REENTRANT")
PW_LIBS   := $(shell $(PKG_CFG) --libs libpipewire-0.3 2>/dev/null || echo "-lpipewire-0.3")

CFLAGS   := -std=c11 -O2 -Wall -Wextra -fPIC $(PW_CFLAGS)
LDFLAGS  := $(PW_LIBS) -lm -lpthread

BUILD_DIR := build
LIB_SO    := $(BUILD_DIR)/libdeftape_engine.so
DAEMON    := $(BUILD_DIR)/deftape-engined
TEST_BIN  := $(BUILD_DIR)/test_engine

.PHONY: all clean test test-c test-live test-lisp

all: $(LIB_SO) $(DAEMON)

$(BUILD_DIR):
	mkdir -p $(BUILD_DIR)

$(LIB_SO): c/deftape_engine.c c/deftape_engine.h | $(BUILD_DIR)
	$(CC) $(CFLAGS) -shared -Wl,-Bsymbolic -o $@ c/deftape_engine.c $(LDFLAGS)

$(DAEMON): c/deftape_engined.c c/deftape_shm.h $(LIB_SO) | $(BUILD_DIR)
	$(CC) $(CFLAGS) -o $@ c/deftape_engined.c -L$(BUILD_DIR) -ldeftape_engine -Wl,-rpath,'$$ORIGIN' $(LDFLAGS)

$(TEST_BIN): c/test_engine.c $(LIB_SO) | $(BUILD_DIR)
	$(CC) $(CFLAGS) -o $@ c/test_engine.c -L$(BUILD_DIR) -ldeftape_engine -Wl,-rpath,'$$ORIGIN' $(LDFLAGS)

test-c: $(TEST_BIN)
	./$(TEST_BIN)

test-live: $(TEST_BIN)
	./$(TEST_BIN) --live

test-lisp: $(DAEMON)
	HOME=/tmp/deftape-test-home XDG_CONFIG_HOME=/tmp/deftape-test-home/.config \
		sbcl --non-interactive --load tests/run-tests.lisp

test: test-c test-lisp

clean:
	rm -rf $(BUILD_DIR)
