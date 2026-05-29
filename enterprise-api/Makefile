##
# Enterprise API
#
# @file
# @version 0.1

GIT_VERSION = $(shell bash version.sh)

.PHONY: all bin

all: bin

dependencies:
	sbcl --non-interactive --no-sysinit --no-userinit \
		 --load ~/quicklisp/setup.lisp \
		 --eval "(ql:quickload '(unix-opts))" \
		 --eval '(ql:write-asdf-manifest-file "quicklisp-manifest.txt")'

tools-check: dependencies
	which buildapp

bin: tools-check
	rm -rf bin && mkdir bin
	buildapp --manifest-file quicklisp-manifest.txt \
		     --asdf-tree ./ \
		     --load-path ./ \
			 --require unix-opts \
		     --load-system enterprise-cli/bin \
		     --eval "(setq enterprise-cli::*version* \"$(GIT_VERSION)\")" \
		     --entry "enterprise-cli:main" \
		     --output bin/enterprise \
		     --logfile build.log

# end
