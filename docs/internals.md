# leaf.el Internals and Contributing

## Contribution

We welcome PR! But It is need sign to FSF.

Travis Cl test `leaf-test.el` with all Emacs version 23 or above.

I think that it is difficult to prepare the environment locally, so I think that it is good to throw PR and test Travis for the time being! Feel free throw PR!

`leaf.el` creates the intended elisp code from DSL with a simple mechanism.

It is clear what internal conversion is done and it is also easy to customize it.



### leaf.el mechanism

1.  Append `leaf-defaults` and `leaf-system-defaults` to `leaf` arguments.
2.  Because `leaf` receives arguments too many format, normalize as plist.
    1.  Normalize plist by `leaf-normalize-plist`.
    2.  Sort plist by `leaf-keyword`.

        ```emacs-lisp
        (:bind
         ("M-s O" . moccur)
         (:isearch-mode-map
          :package isearch
          ("M-o" . isearch-moccur)
          ("M-O" . isearch-moccur-all)))

        ;; => (:leaf-protect (t)
        ;;     :leaf-autoload (t)
        ;;     :bind (("M-s O" . moccur)
        ;;            (:isearch-mode-map
        ;;             :package isearch
        ;;             ("M-o" . isearch-moccur)
        ;;             ("M-O" . isearch-moccur-all)))
        ;;     :leaf-defer (t))
        ```
3.  Run normalizer, and process keyword using below variables

    | Variable Name    | Description                                        |
    |---------------- |-------------------------------------------------- |
    | `leaf--raw`      | The all leaf arguments                             |
    | `leaf--name`     | The name of leaf-block                             |
    | `leaf--key`      | The :keyword of current processing                 |
    | `leaf--keyname`  | The :keyword name as string of current processing  |
    | `leaf--value`    | The arguments which is current processed           |
    | `leaf--body`     | The result of the following keywords and arguments |
    | `leaf--rest`     | The following keywords and arguments               |
    | `leaf--autoload` | The list of pair `(fn . pkg)`                      |
4.  Apply the normalized values to the keyword specific normalizer.

    The definition is `leaf-normalize`, overwrite `leaf--value`.
5.  Run conversion process keyword.

    The conversion definition is `leaf-keywords`, overridden `leaf--body`
6.  Wrap finaly `leaf--body` with `prog1`.



### Adding new keywords

`leaf` normalize argument with `leaf-normalize`, and conversion with `leaf-keywords`.

So, pushing new element these variable, `leaf` can recognize new keywords.

In [leaf-keywords.el](https://github.com/conao3/leaf-keywords.el), you can see practical example, and you can PR it.

Note that leaf only contains keywords for packages that come with the Emacs standard, and that keywords that depend on external packages are added to its repository.
