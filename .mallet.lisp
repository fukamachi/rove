(:mallet-config
 (:extends :default)

 ;; The tests call EVAL on purpose, to define and run test forms at runtime.
 (:for-paths ("tests")
   (:disable :no-eval)))
