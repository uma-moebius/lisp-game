(require "test-core" (merge-pathnames "test-core.lisp" *load-truename*))
(require "test-session" (merge-pathnames "test-session.lisp" *load-truename*))
(require "test-view" (merge-pathnames "test-view.lisp" *load-truename*))
(require "test-sound" (merge-pathnames "test-sound.lisp" *load-truename*))

(snake-test:run-tests)