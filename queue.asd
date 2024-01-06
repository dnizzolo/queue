(defsystem "queue"
  :description "FIFO queue in a vector."
  :author "Daniele Nizzolo <dani.nizzolo@gmail.com>"
  :maintainer "Daniele Nizzolo <dani.nizzolo@gmail.com>"
  :license "MIT"
  :homepage "https://github.com/dnizzolo/queue"
  :source-control (:git "https://github.com/dnizzolo/queue.git")
  :bug-tracker "https://github.com/dnizzolo/queue/issues"
  :serial t
  :components ((:file "queue"))
  :depends-on ("alexandria")
  :in-order-to ((test-op (test-op "queue/test"))))

(defsystem "queue/test"
  :description "Tests for the queue."
  :author "Daniele Nizzolo <dani.nizzolo@gmail.com>"
  :maintainer "Daniele Nizzolo <dani.nizzolo@gmail.com>"
  :license "MIT"
  :homepage "https://github.com/dnizzolo/queue"
  :source-control (:git "https://github.com/dnizzolo/queue.git")
  :bug-tracker "https://github.com/dnizzolo/queue/issues"
  :serial t
  :components ((:file "test"))
  :depends-on ("queue" "parachute")
  :perform (test-op (op c) (symbol-call :parachute :test :queue/test)))
