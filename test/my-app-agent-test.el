;;; my-app-agent-test.el --- Tests for what my-app-agent.el sets in claude-code-ide  -*- lexical-binding: t; -*-

;;; Commentary:

;; my-app-agent.el turns executeCode off by setting a variable of the
;; package's, and a variable renamed upstream fails quietly: the setting
;; lands on a name nothing reads, and the tool is offered again.
;;
;; Against straight's build of the package, so it is skipped where straight
;; has not built it.

;;; Code:

(require 'ert)
(require 'my-test)

(defconst my-app-agent-test--build
  (expand-file-name "straight/build" (or (getenv "STRAIGHT_DIR")
                                         (expand-file-name "~/.emacs.d")))
  "Where straight builds packages.")

(defvar my-app-agent-test--available
  (when (file-directory-p (expand-file-name "claude-code-ide" my-app-agent-test--build))
    (dolist (dir (directory-files my-app-agent-test--build t "\\`[^.]"))
      (add-to-list 'load-path dir t))
    (require 'claude-code-ide-mcp nil t))
  "Non-nil when claude-code-ide could be loaded.")

(defvar claude-code-ide-enable-execute-code)

(ert-deftest my-app-agent-test-execute-code-follows-the-variable ()
  "executeCode is offered when the variable is non-nil, and only then."
  (skip-unless my-app-agent-test--available)
  (let ((claude-code-ide-enable-execute-code t))
    (should (assoc "executeCode" (claude-code-ide-mcp--build-tool-list))))
  (let ((claude-code-ide-enable-execute-code nil))
    (should-not (assoc "executeCode" (claude-code-ide-mcp--build-tool-list)))))

(provide 'my-app-agent-test)
;;; my-app-agent-test.el ends here
