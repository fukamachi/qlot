(:mallet-config
 (:extends :default)
 (:enable :progn-in-conditional)
 (:enable :defpackage-interned-symbol)
 (:enable :bare-float-literal)
 (:enable :missing-otherwise)
 (:ignore "quicklisp-client/**" ".qlot/**" ".bundle-libs/**"))
