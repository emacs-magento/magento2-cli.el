EMACS ?= emacs
# An ERT selector, such as '"cache"' to run only the tests whose name
# matches "cache".
SELECTOR ?= t

BATCH = $(EMACS) -Q --batch -L .
DEPS_DIR = .deps
PACKAGES = --eval "(progn (require 'package) \
  (setq package-user-dir (expand-file-name \"$(DEPS_DIR)\") \
        package-directory-list nil) \
  (package-initialize))"

ELS = magento2-cli.el
TESTS = test/magento2-cli-test.el
AUTOLOADS = magento2-cli-autoloads.el

.PHONY: all compile autoloads checkdoc package-lint lint test deps clean

all: compile lint test

compile:
	$(BATCH) -L test --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(ELS) $(TESTS)

autoloads: $(AUTOLOADS)

$(AUTOLOADS): $(ELS)
	$(BATCH) --eval "(progn (require 'package) \
	  (package-generate-autoloads \"magento2-cli\" default-directory))"

checkdoc:
	$(BATCH) --eval "(setq checkdoc-create-error-function \
	  (lambda (text start _end &optional _unfixable) \
	    (error \"%s:%d: %s\" (buffer-file-name) (line-number-at-pos start) text)))" \
	  --eval "(dolist (file '($(foreach f,$(ELS) $(TESTS),\"$(f)\"))) \
	    (checkdoc-file file))"

package-lint: $(DEPS_DIR)
	$(BATCH) $(PACKAGES) -l package-lint \
	  --eval '(setq package-lint-main-file "magento2-cli.el")' \
	  -f package-lint-batch-and-exit $(ELS)

lint: checkdoc package-lint

test:
	$(BATCH) -L test -l magento2-cli-test \
	  --eval "(ert-run-tests-batch-and-exit (quote $(SELECTOR)))"

deps: $(DEPS_DIR)

$(DEPS_DIR):
	$(BATCH) $(PACKAGES) --eval "(progn \
	  (push '(\"melpa\" . \"https://melpa.org/packages/\") package-archives) \
	  (package-refresh-contents) \
	  (package-install 'package-lint))"

clean:
	rm -rf *.elc test/*.elc $(AUTOLOADS) $(DEPS_DIR)
