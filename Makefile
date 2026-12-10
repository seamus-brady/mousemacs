EMACS ?= emacs

.PHONY: test clean

# Load the config in a sandbox (.test-home/) and run the ERT tests.
# The first run downloads all packages, so it takes a minute or two.
test:
	$(EMACS) --batch -l test/run-tests.el

clean:
	rm -rf .test-home
