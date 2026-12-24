---
name: in-and-out
description: How to choose the shape of data before writing the code that uses it - the ways in, the way out, when two values are the same - after Per Martin-Löf, with the sums of Sinopia in Emacs Lisp. Use it when a change needs a new kind of value, a state, a status, a flag, an optional field, a plist or a struct, when a function answers yes or no and its caller has to look again, and when someone asks how to model something or which type it should be (modellare, che tipo è, quali casi, uno stato, stati impossibili).
---

# In and out

A type is how one enters it and how one leaves it, and nothing else. Say both before writing the
code that uses it. This is the shape only: for the code after it, use the skill `law-first`.

## Is it needed?

A number, a string or a list that can be any number, string or list stays what it is. So does a
value that one function makes and uses. Do not add a case for a day that has not come. If the data
is there already and only its shape is wrong, changing it is a refactoring: use that skill.

## In order

1. **The ways in.** Write the constructors, one for each thing it can be, each with only what is
   known in that case. A field that is nil « when it is not that case » says that a constructor is
   missing. So do two flags that cannot both be true.
2. **The senseless value.** Try to build three values that mean nothing. If the constructors let
   one through, change the constructors, not the code that will meet it. If you leave one, say so.
3. **The way out.** One case for each constructor, and no `_` that takes the rest: it would take
   the constructor of tomorrow too. If a constructor holds a value of the same type, the function
   calls itself on that part, and on nothing else: so it ends.
4. **When two are the same.** `equal` has to be the answer. So one thing is written in one way
   only: no order that does not matter, no field that is computed from the others, no buffer or
   marker inside.

## In Sinopia

Not `(:running t :percent 40 :file nil :error nil)`, which can be running and failed at once, but:

```elisp
(defconst download-percent
  (sinopia-card-of 'download-percent
                   (lambda (value) (and (natnump value) (<= value 100)))
                   (sinopia-gen-element (number-sequence 0 100)))
  "The card of a percentage: from 0 to 100.")

(sinopia-defdata download
  (waiting)
  (running (percent download-percent))
  (done (file sinopia-string))
  (failed (reason sinopia-string)))

(defun download-label (download)
  "What DOWNLOAD shows in the list."
  (pcase-exhaustive download
    ('(waiting) "waiting")
    (`(running ,percent) (format "%d%%" percent))
    (`(done ,file) file)
    (`(failed ,reason) (format "failed: %s" reason))))
```

**Nobody checks before running.** `(download-running "x")` is built without a word, and a case that
is missing in `pcase-exhaustive` is an error only when a value falls there. So a law has to send
them all:

```elisp
(sinopia-law 'download-always-has-a-label
             "Every download has a label."
             (list (sinopia-card-gen download))
             (lambda (download) (stringp (download-label download))))
```

The day a constructor is added, this law is red until the function has its case. Write one for each
function that leaves the type. A field with a card, as `(percent download-percent)`, is generated as
the card says, and `sinopia-case` refuses a value where it is something else; a field that is only a
name is anything. With `sinopia-nat` in its place, `(running 300)` would be a download: it was the
senseless value of step 2.

That in and out agree is `(sinopia-card-laws CARD)`. `sinopia-defdata` makes them agree by itself:
put those laws in the tests when you write a card by hand, or a card for a field.

## An answer that carries its proof

A function that says only yes makes its caller look again, and the second look can disagree with
the first. When the caller needs what was found, give that:

| Instead of                                | Give                                                  |
|-------------------------------------------|-------------------------------------------------------|
| t, and the caller looks for it again      | what was found: `(list VALUE)`, or nil, `sinopia-maybe` |
| nil, and nobody knows why                 | `(sinopia-ok VALUE)` or `(sinopia-err REASON)`        |
| a check on a text, in each who uses it    | one function at the edge, from the text to the value  |

What comes from outside (a file, JSON, a person, a process) becomes a value, or a reason, in one
place. From there on it is of the type, and nobody checks it again. A plain predicate is right when
its answer only chooses a branch.

## Before saying it is done

Say the constructors, a line each, and which senseless values you tried. If you added a constructor
to a type that was there, say where you looked for who leaves it, in the other repositories too.
