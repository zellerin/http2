# Check that all asdf systems load

check_system ()
{
    name="$1"
    sbcl --quit --non-interactive --no-userinit --load "$HOME/quicklisp/setup.lisp" --eval "(setq  ql:*local-project-directories* '(\"~/projects/\"))" --eval "(defvar *component* 'None)" \
    --eval "(defmethod asdf:perform :around (op (c asdf:source-file))
  (setf *component*  (asdf:component-pathname c))
      (call-next-method))" \
    --eval "(handler-case (ql:quickload \"$name\") (error (e) (format t \"~3%//////////~%~a~%~a~%\" *component* \"$name\") (describe e) (terpri) (sb-posix:exit 1)))"
    #sbcl --non-interactive --no-sysinit -no-userinit --load "$HOME/quicklisp/setup.lisp" --eval "(ql:quickload \"$name\")"
}

if which sed
then
    SED=sed
fi

if which gsed
then
    SED=gsed
fi

systems=$($SED '/(defsystem/{s/.*defsystem "\([^"]*\)".*/\1/g;p};d' ./http2.asd)

for system in $systems
do
    check_system $system || exit 1
done
