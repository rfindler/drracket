#lang scribble/manual
@(require (for-label racket drracket/insulated-read-language
                     syntax-color/lexer-contract
                     syntax-color/color-textoid)
          racket/match
          racket/contract
          scribble/examples
          drracket/insulated-read-language)

@(define the-eval (make-base-eval))
@(the-eval '(require drracket/insulated-read-language))

@title{Insulated Read Language}
@defmodule[drracket/insulated-read-language]

This library manages access to information about a
@tt{#lang}-based language that is available via
@racket[read-language]. The language's
@racket[read-language] function is not trusted to work
correctly and this library creates a new kind of value
called an @deftech{irl} that encapsulates access to the
@racket[read-language] function, catching errors that it
raises and substituing in default values if an error ever is
raised.

This library does not currently provide full protection
against malicious languages whose @racket[read-language]
function (or the procedures it returns) are attempting to
subvert the encapsulation. Instead, it just tries to recover
from common failure modes via catching exceptions.

@; this doesn't run because `make-irl` loads drracket/tool-lib which seems quite problematic!
@;{
@examples[
 #:eval the-eval
 #:label "Here's an example illustrating a typical use when nothing goes wrong:"

 (code:comment "instead of void, pass a real callback here to be alerted of failures")
 (define an-irl (make-irl (current-directory) void))

 (code:comment "inform the irl of the language being used by")
 (code:comment "supplying it a port that it can call `read-language` on")
 (reset-irl! an-irl (open-input-string "#lang racket"))

 (code:comment "interrogate the language via `call-read-language`")
 (call-read-language an-irl 'drracket:paren-matches #f)]

}
 
@;{
@defproc[(make-simple-irl [dir path-string?]
                          [fail (-> exn:fail? any)])
         irl?]{
               
 Creates a new @tech{irl} by calling @racket[make-irl],
 passing along @racket[dir] and @racket[fail] and passing
 these for the other arguments:

 @itemlist[
 @item{
   For @racket[_keys->contracts], passes @racket[simple-irl-keys+contracts].
  }
 @item{For @racket[_shared-modules], passes the empty list (meaning only @racketmodname[racket/contract] is shared}
 @item{For @racket[_in-dynamic-extent], passes @racket[(λ (t) (t))], meaning that the dynamic
   extent of a call into read language is not specially adjusted.
  }
 ]
}
}
@defproc[(make-irl [dir path-string?]
                   [fail (-> exn:fail? any)]
                   [#:shared-modules shared-modules
                    '(racket/contract)
                    (listof (or module-path? resolved-module-path?))]
                   [#:in-dynamic-extent in-dynamic-extent (-> (-> any) any) (λ (t) (t))]
                   )
         irl?]{
Creates a new @tech{irl}.

 The @racket[dir] argument is used to set
 @racket[current-directory] and
 @racket[current-load-relative-directory] when calling into
 the language's @racket[read-language] result.

 The @racket[fail] argument is called when an error is raised
 while using the language's @racket[read-language] result.

 The @racket[shared-modules] are add to the newly created
 @tech[#:doc '(lib "scribblings/guide/guide.scrbl")]{namespace}
 used when calling the language's @racket[read-language]
 function using @racket[namespace-attach-module], copying
 from the namespace active when @racket[reset-irl!] is
 called. The module @racketmodname[racket/contract] is always
 shared, no matter what @racket[shared-modules] is.

 When calling into the @racket[read-language] function of the language,
 the @racket[in-dynamic-extent] function is always called; it is
 expected to return whatever values its argument thunk returns.
 
}

@defproc[(reset-irl!
          [irl irl?]
          [lang-port input-port?]
          [#:flush-cache? flush-cache? #f boolean?]
          [#:directory dir #f (or/c path-string? #f)]
          [#:in-dynamic-extent in-dynamic-extent (or/c #f (-> (-> any) any))])
         void?]{

 Changes @racket[irl] to match the language at the beginning of @racket[lang-port];
 this function calls @racket[read-language] to get the thunk it returns.

 If @racket[flush-cache?] is @racket[#t], then the namespace held inside
 @racket[irl] is discarded and a new one is created (using the same
 @racket[_shared-modules] as when the @racket[irl] was created). If
 the @racket[dir] or @racket[in-dynamic-extent] are not @racket[#f], then
 the @racket[irl] is updated to them, as if they were passed to @racket[make-irl]
 in the first place.
}

@defproc[(call-read-language [irl irl?]
                             [key recognized-read-language-symbol/c]
                             [default any/c])
         any]{

 Calls the @racket[read-language] returned by the last time
 that @racket[reset-irl!] was called with @racket[irl]. If
 @racket[reset-irl!] has not yet been called with @racket[irl],
 then @racket[default] is returned.

 During the dynamic extent of the call to the
 @racket[read-language] function's result that
 @racket[call-read-language] invokes, there are exception
 handlers installed that catch any errors. Similarly, if the
 result of that key is another function, then it too is
 wrapped with checks for errors. If an error occurs, then any
 results that have come from the function are discarded and a
 default value is returned instead and the function passed as
 the @racket[_fail] argument to @racket[make-irl] is called
 with the exception. From that point forward, until
 @racket[reset-irl!] is called, the default values are used.
}

@;{
@defthing[simple-irl-keys+contracts (hash/c symbol? contract? #:immutable #t)]{
  This is a mapping from symbols to contracts for the results of a use of
  by @racket[call-read-language]. It is currently these:
 @(let ()
    (define documented-syms '())
    (define (one sym ctc)
      (set! documented-syms (sort (cons sym documented-syms) symbol<?))
      @item{@(racketvalfont (format "'~a" sym)) : @ctc})
    (define available-syms
      (sort (hash-keys simple-irl-keys+contracts) symbol<?))
    (begin0
      (itemlist
       (one 'color-lexer @racket[lexer*/c])
       (one 'drracket:default-extension
            @racket[(or/c #f (and/c string? (not/c #rx"[.]")))])
       (one 'drracket:submit-predicate
            @racket[(or/c (-> input-port? boolean? boolean?) #f)])
       (one 'drracket:paren-matches
            @racket[(or/c #f (listof (list/c symbol? symbol?)))])
       (one 'drracket:quote-matches
            @racket[(or/c #f (listof char?))])
       (one 'drracket:indentation
            @racketblock[(or/c (-> (is-a?/c color-textoid<%>)
                                   exact-nonnegative-integer?
                                   (or/c #f exact-nonnegative-integer?))
                               #f)])
       (one 'drracket:range-indentation
            @racketblock[(or/c (-> (is-a?/c color-textoid<%>)
                                   exact-nonnegative-integer?
                                   exact-nonnegative-integer?
                                   (or/c #f (listof (list/c exact-nonnegative-integer? string?))))
                               #f)])
       (one 'drracket:grouping-position
            @racketblock[(or/c (-> (is-a?/c color-textoid<%>)
                                   natural? natural? (or/c 'up 'down 'backward 'forward)
                                   (or/c #f #t natural?))
                               #f)])
       (one 'drracket:default-filters
            @racket[(or/c #f (listof (list/c string? string?)))]))
      (unless (equal? documented-syms available-syms)
        (error 'insulated-read-language.scrbl
               "documnted and available symbols don't match\n  docum: ~s\n  avail: ~s"
               documented-syms available-syms))))
}
}

@defproc[(get-read-language-port-start+end [irl irl?])
         (values (or/c #f exact-nonnegative-integer?)
                 (or/c #f exact-nonnegative-integer?))]{
  Returns the portion of the port last passed to @racket[reset-irl!]
 that determined the name of the language.

 If no language was present in the port (e.g if
 @litchar{#lang} did not appear) or @racket[reset-irl!] has
 not yet been called, this function returns two @racket[#f]s.

 Otherwise, the first restult is the place where the @litchar{#} in
 the @litchar{#lang} appeared and the second result is the end of the
 language that followed the @litchar{#lang}.

 }

@defproc[(get-read-language-last-position [irl irl?])
         (or/c #f exact-nonnegative-integer?)]{

 Returns the position where @racket[read-language] stopped reading
 in the port given to @racket[reset-irl!] or @racket[#f] if
 @racket[reset-irl!] has not yet been called.
}

@defproc[(get-read-language-name [irl irl?]) (or/c #f string?)]{

 Returns the name of the language (the portion following
 @litchar{#lang }) in the port last passed to @racket[reset-irl!],
 or @racket[#f] if one has not yet been passed.
}
