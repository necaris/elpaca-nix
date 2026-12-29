EMACS ?= emacs
PACKAGE := elpaca-nix
EL := $(PACKAGE).el
TEST_EL := test/$(PACKAGE)-test.el
COVERAGE_FILE ?= coverage.lcov
ELPACA_DIR ?=
EXTRA_LOAD_PATH := $(if $(ELPACA_DIR),-L $(ELPACA_DIR),)
BATCH := $(EMACS) --batch -L . -L test $(EXTRA_LOAD_PATH)

.PHONY: all compile checkdoc lint relint test coverage clean

all: compile checkdoc lint relint test

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(EL) $(TEST_EL)

checkdoc:
	$(BATCH) --eval "(progn (require 'checkdoc) \
	  (setq checkdoc-diagnostic-buffer \"*checkdoc*\") \
	  (with-current-buffer (find-file-noselect \"$(EL)\") \
	    (checkdoc-current-buffer t)) \
	  (with-current-buffer (get-buffer-create \"*checkdoc*\") \
	    (goto-char (point-min)) \
	    (when (re-search-forward \"^$(EL):\" nil t) \
	      (message \"%s\" (buffer-string)) (kill-emacs 1))))"

lint:
	$(BATCH) -l package-lint -f package-lint-batch-and-exit $(EL)

relint:
	$(BATCH) -l relint -f relint-batch $(EL)

test:
	$(BATCH) -l $(TEST_EL) -f ert-run-tests-batch-and-exit

coverage:
	rm -f $(EL:.el=.elc) $(TEST_EL:.el=.elc) $(COVERAGE_FILE)
	$(BATCH) -l undercover \
	  --eval '(progn (setq undercover-force-coverage t) (undercover "$(EL)" (:report-file "$(COVERAGE_FILE)") (:report-format (quote lcov)) (:merge-report nil) (:send-report nil)))' \
	  -l $(TEST_EL) \
	  --eval '(let ((r (ert-run-tests-batch))) (princ (format "\n%s\n" (undercover-text--create-report))) (kill-emacs (if (zerop (ert-stats-completed-unexpected r)) 0 1)))'

clean:
	rm -rf *.elc test/*.elc $(COVERAGE_FILE) coverage.txt
