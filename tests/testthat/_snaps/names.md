# names_inform_repair() formats each name

    Code
      names_inform_repair(old, new)
    Message
      New names:
      * `` -> `...1`
      * `x` -> `x...2`
      * `a b` -> `a.b`
      * `{x}` -> `.x.`
      * `%s` -> `.s`
      * `\1` -> `.1`
      * `` a`b `` -> `a.b`
      * `` -> `...9`

