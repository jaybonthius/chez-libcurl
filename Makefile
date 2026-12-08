SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
H2O_DIR ?= ../chez-h2o
LEVEL ?= 2
OBJ := build/o$(LEVEL)
# chez-h2o is named by its objects alone: its library includes a generated
# file that Chez could find only from chez-h2o's own directory.
DEPENDENCIES := $(TEST_DIR)/build/obj/src:$(H2O_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:tests/lib::$(OBJ)/tests/lib:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))
BENCH_PORT ?= 18790
PYTHON ?= python3

CURL_SOURCE := vendor/curl
CURL_BUILD := build/curl
CURL_LIBRARY := $(CURL_BUILD)/cmake/lib/libcurl.$(if $(filter Darwin,$(shell uname -s)),dylib,so)
# On macOS Homebrew's openssl@3 is taken over what pkg-config finds, which
# is OpenSSL 4 whenever both are installed, as chez-h2o's build does. Some
# cmake builds (Nix's) do not search the system prefix, so pkg-config names
# zlib's.
OPENSSL_PREFIX := $(or $(if $(filter Darwin,$(shell uname -s)),$(wildcard $(shell brew --prefix openssl@3 2>/dev/null))),$(shell pkg-config --variable=prefix openssl 2>/dev/null))
CURL_PROTOCOLS_OFF := DICT FILE FTP GOPHER IMAP IPFS LDAP LDAPS MQTT POP3 RTSP SMTP TELNET TFTP WEBSOCKETS
CURL_CMAKE_OPTIONS = -DCMAKE_BUILD_TYPE=Release -DBUILD_SHARED_LIBS=ON -DBUILD_STATIC_LIBS=OFF \
  -DBUILD_CURL_EXE=ON -DBUILD_TESTING=OFF -DBUILD_EXAMPLES=OFF -DBUILD_LIBCURL_DOCS=OFF \
  -DBUILD_MISC_DOCS=OFF -DENABLE_CURL_MANUAL=OFF -DCURL_DISABLE_INSTALL=ON -DPICKY_COMPILER=OFF \
  -DCURL_USE_PKGCONFIG=ON -DCURL_USE_OPENSSL=ON $(if $(OPENSSL_PREFIX),-DOPENSSL_ROOT_DIR=$(OPENSSL_PREFIX)) \
  -DZLIB_ROOT=$(shell pkg-config --variable=prefix zlib) -DCURL_ZLIB=ON -DCURL_BROTLI=ON -DCURL_ZSTD=ON \
  -DUSE_NGHTTP2=OFF -DUSE_NGTCP2=OFF -DUSE_QUICHE=OFF -DUSE_LIBIDN2=OFF -DCURL_USE_LIBPSL=OFF \
  -DCURL_USE_LIBSSH2=OFF -DCURL_USE_LIBSSH=OFF -DCURL_USE_GSSAPI=OFF -DCURL_DISABLE_ALTSVC=ON \
  $(CURL_PROTOCOLS_OFF:%=-DCURL_DISABLE_%=ON)

.PHONY: deps build curl test differential bench clean $(TESTS:%=run/%)

deps:
	$(MAKE) -C $(TEST_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build
	$(MAKE) -C $(H2O_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build: curl
	$(CAP) $(SCHEME) -q --libdirs '$(DEPENDENCIES)' --script build.ss $(LEVEL) $(OBJ)

# cmake decides what is stale in libcurl, but a changed option needs a
# fresh configuration: the cache keeps an option dropped from the list. Its
# make would otherwise join this make's job server and warn.
curl:
	@mkdir -p $(CURL_BUILD)
	@echo '$(CURL_CMAKE_OPTIONS)' > $(CURL_BUILD)/options.new
	@cmp -s $(CURL_BUILD)/options.new $(CURL_BUILD)/options || { \
	  rm -rf $(CURL_BUILD)/cmake; \
	  $(CAP) cmake -S $(CURL_SOURCE) -B $(CURL_BUILD)/cmake \
	    $(CURL_CMAKE_OPTIONS) > $(CURL_BUILD)/configure.log 2>&1 || \
	  { cat $(CURL_BUILD)/configure.log; exit 1; }; \
	  mv $(CURL_BUILD)/options.new $(CURL_BUILD)/options; }
	@env -u MAKEFLAGS -u MAKELEVEL -u MFLAGS $(CAP) \
	  cmake --build $(CURL_BUILD)/cmake --target libcurl_shared --parallel $(CPUS)
	@$(MAKE) -s --no-print-directory build/gen/libcurl/layout.sls

CPUS = $(shell nproc 2>/dev/null || sysctl -n hw.ncpu)

# The names of libcurl's error codes are read from its header, as C has no
# way to list an enumeration's members.
$(CURL_BUILD)/codes.h: $(CURL_SOURCE)/include/curl/curl.h
	awk '/^typedef enum \{/ { block = ""; inside = 1 } inside { block = block $$0 "\n" } /^\} CURLcode;/ { printf "%s", block; inside = 0 }' $< \
	  | sed -n -E 's/^ *(CURLE_[A-Z0-9_]+).*/CODE(\1)/p' > $@.new && mv $@.new $@

build/gen/libcurl/layout.sls: src/libcurl/layout.c $(CURL_BUILD)/codes.h $(CURL_LIBRARY)
	@mkdir -p build/gen/libcurl
	$(CC) -std=c11 -I$(CURL_SOURCE)/include -I$(CURL_BUILD) -DCURL_SHARED_OBJECT='"$(abspath $(CURL_LIBRARY))"' -o $(CURL_BUILD)/layout src/libcurl/layout.c
	$(CURL_BUILD)/layout > $@.new && mv $@.new $@

test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@err=$$(mktemp); \
	SERVER="$(SCHEME) --libdirs '$(LIBDIRS)' --program $(OBJ)/tests/server.so" \
	  $(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --program ./$(OBJ)/$(*:.sps=.so) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

# The curl program is configured with the library and built from the same
# libcurl, so that a difference from it is the library's own.
differential: build
	@env -u MAKEFLAGS -u MAKELEVEL -u MFLAGS $(CAP) \
	  cmake --build $(CURL_BUILD)/cmake --target curl --parallel $(CPUS)
	SCHEME='$(SCHEME)' LIBDIRS='$(LIBDIRS)' CURL=$(CURL_BUILD)/cmake/src/curl \
	  $(CAP) $(PYTHON) tests/differential/run.py

# Each level runs in a process of its own, as optimize-level applies to the
# libraries a process compiles.
bench:
	$(MAKE) build LEVEL=2
	$(MAKE) build LEVEL=3
	$(CAP) $(SCHEME) -q --script bench/bench.ss '$(SCHEME)' '$(DEPENDENCIES)' $(BENCH_PORT)

clean:
	rm -rf build
