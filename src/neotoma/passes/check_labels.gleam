import gleam/list
import gleam/string
import neotoma/ir/grammar as g
import neotoma/unicode

pub type InvalidLabel {
  InvalidLabel(rule: String, binding: String, expr: g.Expression)
}

pub fn check_labels(grammar: g.Grammar) -> Result(Nil, List(InvalidLabel)) {
  let invalid = list.flat_map(grammar.rules, check_labels_definition)
  case invalid {
    [] -> Ok(Nil)
    _ -> Error(invalid)
  }
}

fn check_labels_definition(definition: g.Definition) -> List(InvalidLabel) {
  check_label_expr(definition.name, definition.expr)
}

fn check_label_expr(rule: String, expr: g.Expression) -> List(InvalidLabel) {
  case expr {
    g.Primary(primary: g.Labeled(expr:, binding:)) -> {
      case is_valid_label(binding) {
        False -> [InvalidLabel(rule:, binding:, expr:)]
        True -> []
      }
    }

    g.Primary(primary: g.Atomic(_)) -> []
    g.Primary(primary: g.Assert(expression))
    | g.Primary(primary: g.Deny(expression))
    | g.Primary(primary: g.Optional(expression))
    | g.Primary(primary: g.ZeroOrMore(expression))
    | g.Primary(primary: g.OneOrMore(expression)) ->
      check_label_expr(rule, expression)
    g.Sequence(exprs:, code: _) | g.Choice(exprs) ->
      list.flat_map(exprs, check_label_expr(rule, _))
  }
}

@internal
pub fn is_valid_label(binding: String) -> Bool {
  case string.pop_grapheme(binding) {
    Error(_) | Ok(#("_", _)) -> False
    Ok(#(init, rest)) -> {
      case unicode.category(init) {
        unicode.Letter("uppercase") -> is_valid_label_tail(rest)
        _ -> False
      }
    }
  }
}

fn is_valid_label_tail(rest: String) -> Bool {
  case string.pop_grapheme(rest) {
    Error(_) -> True
    Ok(#("_", rest)) -> is_valid_label_tail(rest)
    Ok(#(char, rest)) -> {
      case unicode.category(char) {
        unicode.Letter(_) | unicode.Number(_) -> is_valid_label_tail(rest)
        _ -> False
      }
    }
  }
}
