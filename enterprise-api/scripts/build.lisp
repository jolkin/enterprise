(asdf:load-system :enterprise-cli/bin)

(sb-ext:save-lisp-and-die "enterprise"
                          :toplevel 'enterprise-cli:main
                          :executable t)
