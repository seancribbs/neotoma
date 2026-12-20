pub type Category {
  // {letter, uppercase | lowercase | titlecase | modifier | other} |
  Letter(String)
  // {mark, non_spacing | spacing_combining | enclosing} |
  Mark(String)
  // {number, decimal | letter | other} |
  Number(String)
  // {separator, space | line | paragraph} |
  Separator(String)
  // {other, control | format | surrogate | private | not_assigned} |
  Other(String)
  // {punctuation, connector | dash | open | close | initial | final | other} |
  Punctuation(String)
  // {symbol, math | currency | modifier | other}.
  Symbol(String)
}

@external(erlang, "neotoma_ffi", "unicode_category")
pub fn category(char: String) -> Category
