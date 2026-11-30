# Makefile for the GitHub Copilot SDK for COBOL (GnuCOBOL)
#
# Requirements: GnuCOBOL (cobc) 3.0 or later and the C compiler it uses
# Install: apt install gnucobol  OR  brew install gnucobol
#
# The sources are fixed-format COBOL in GnuCOBOL's default dialect. A program
# that uses the SDK COPYs the session engine (COPILOT-SESSION-WS.cpy and
# COPILOT-SESSION-PROC.cpy) and is linked with COPILOT-CLIENT.cob and the pipe
# transport src/copilot_pipe.c, for example:
#   cobc -x -I src my-program.cob src/COPILOT-CLIENT.cob src/copilot_pipe.c

COBC       = cobc
COPYBOOKDIR = src
SRCDIR     = src
EXDIR      = examples
TESTDIR    = tests
BUILDDIR   = build

SOURCES    = $(SRCDIR)/COPILOT-CLIENT.cob \
             $(SRCDIR)/COPILOT-JSONRPC.cob \
             $(SRCDIR)/COPILOT-SESSION.cob

COPYBOOKS  = $(SRCDIR)/COPILOT-TYPES.cpy \
             $(SRCDIR)/COPILOT-VERSION.cpy \
             $(SRCDIR)/COPILOT-SESSION-OPTS.cpy \
             $(SRCDIR)/COPILOT-SESSION-WS.cpy \
             $(SRCDIR)/COPILOT-SESSION-PROC.cpy \
             $(SRCDIR)/COPILOT-PARAMS.cpy

CLIENT     = $(SRCDIR)/COPILOT-CLIENT.cob $(SRCDIR)/copilot_pipe.c
EXAMPLE    = $(EXDIR)/BASIC-EXAMPLE.cob
TEST       = $(TESTDIR)/TEST-CLIENT.cob $(TESTDIR)/TEST-HANDLERS.cob
# The unit tests replace the pipe transport with a scripted one.
TEST_LINK  = $(SRCDIR)/COPILOT-CLIENT.cob $(TESTDIR)/fake_pipe.c

.PHONY: all clean lib example test check conformance help

all: lib example test

$(BUILDDIR):
	mkdir -p $(BUILDDIR)

# Build the SDK modules as callable objects. COPILOT-CLIENT's entry points
# are only found once its module is loaded: run with
# COB_LIBRARY_PATH=build COB_PRE_LOAD=COPILOT-CLIENT (or link
# COPILOT-CLIENT.cob into the program as shown above).
lib: $(BUILDDIR)
	$(COBC) -m -I $(COPYBOOKDIR) \
		$(SRCDIR)/COPILOT-JSONRPC.cob -o $(BUILDDIR)/COPILOT-JSONRPC.so
	$(COBC) -m -I $(COPYBOOKDIR) \
		$(SRCDIR)/COPILOT-SESSION.cob -o $(BUILDDIR)/COPILOT-SESSION.so
	$(COBC) -b -I $(COPYBOOKDIR) \
		$(CLIENT) -o $(BUILDDIR)/COPILOT-CLIENT.so
	@echo "=== COBOL SDK modules built ==="

# Build the example program
example: $(BUILDDIR)
	$(COBC) -x -I $(COPYBOOKDIR) \
		$(EXAMPLE) $(CLIENT) -o $(BUILDDIR)/basic-example
	@echo "=== Example built: $(BUILDDIR)/basic-example ==="

# Build and run the unit tests
test: $(BUILDDIR)
	$(COBC) -x -I $(COPYBOOKDIR) -I $(TESTDIR) \
		$(TEST) $(TEST_LINK) -o $(BUILDDIR)/test-client
	@echo "=== Test built: $(BUILDDIR)/test-client ==="
	@echo "Running tests..."
	./$(BUILDDIR)/test-client
	@echo "=== Tests complete ==="

# Syntax check only (no linking)
check:
	$(COBC) -fsyntax-only -I $(COPYBOOKDIR) $(SOURCES)
	$(COBC) -fsyntax-only -I $(COPYBOOKDIR) $(EXAMPLE)
	$(COBC) -fsyntax-only -I $(COPYBOOKDIR) -I $(TESTDIR) $(TEST)
	$(COBC) -fsyntax-only -I $(COPYBOOKDIR) -I conformance \
		conformance/CONFORMANCE-CLIENT.cob conformance/CONFORMANCE-HANDLERS.cob
	@echo "=== Syntax check passed ==="

# Build the protocol conformance client (see conformance/README.md)
conformance:
	bash conformance/build.sh

clean:
	rm -rf $(BUILDDIR) conformance/build
	@echo "=== Clean complete ==="

help:
	@echo "Copilot SDK for COBOL - Build targets:"
	@echo "  make all          - Build library, example, and tests"
	@echo "  make lib          - Build SDK shared modules"
	@echo "  make example      - Build example program"
	@echo "  make test         - Build and run tests"
	@echo "  make check        - Syntax check only"
	@echo "  make conformance  - Build the protocol conformance client"
	@echo "  make clean        - Remove build artifacts"
