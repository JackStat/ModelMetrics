# Run from the repository root. Keep the framework and executable out of R builds.
CACHE := tools/ci/.local
CATCH := $(CACHE)/catch.hpp
SHA256 := 3725c0f0a75f376a5005dde31ead0feb8f7da7507644c201b814443de8355170

.PHONY: native sanitize
sanitize: SANITIZERS := -g -fno-omit-frame-pointer -fsanitize=address,undefined -fno-sanitize-recover=all
native sanitize: $(CATCH)
	printf '%s  %s\n' $(SHA256) $(CATCH) | shasum -a 256 -c -
	$(CXX) -std=c++17 -Wall -Wextra -pedantic $(SANITIZERS) -I$(CACHE) -Isrc tools/ci/native.cpp -o $(CACHE)/$@
	$(CACHE)/$@

$(CATCH):
	mkdir -p $(CACHE)
	curl -fsSL --retry 3 https://raw.githubusercontent.com/catchorg/Catch2/v2.13.10/single_include/catch2/catch.hpp -o $@.tmp
	mv $@.tmp $@
