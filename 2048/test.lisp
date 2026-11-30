(require "test-core" (merge-pathnames "test-core.lisp" *load-truename*))
(require "test-view" (merge-pathnames "test-view.lisp" *load-truename*))

(test-kit:run-tests)
