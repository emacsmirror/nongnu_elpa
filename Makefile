# SPDX-License-Identifier: GPL-2.0-or-later

test:
	emacs -batch -l tests/undo-fu-session-test.el -f undo-fu-session-test-run-all
	emacs -batch -l tests/undo-fu-session-test-markers.el -f ert-run-tests-batch-and-exit
	emacs -batch -l tests/undo-fu-session-test-compression.el -f ert-run-tests-batch-and-exit
