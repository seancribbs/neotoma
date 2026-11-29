import gleam/int
import gleam/list
import gleam/string
import neotoma/ir/grammar
import neotoma/ir/no_classes as out
// "trie"
//
// "<" / "<=" / "<==" / "<<=" / "<<<"
// <
//   =
//    =
//      FatLeftArrow
//   LessThanEqual
//   <
//
// LT
//
// case Input of
//   <<"">>

pub fn expand_charclasses(g: grammar.Grammar) -> out.Grammar {
  out.Grammar(name: g.name, rules: list.map(g.rules, expand_charclasses_def), top_level_code: g.top_level_code)
}

fn expand_charclasses_def(
  definition: grammar.Definition,
) -> out.Definition {
  out.Definition(
    name: definition.name,
    expr: expand_charclasses_expr(definition.expr),
  )
}

fn expand_charclasses_expr(expr: grammar.Expression) -> out.Expression {
  case expr {
    grammar.Primary(prim) -> expand_charclasses_prim(prim)
    grammar.Sequence(exprs, code) ->
      out.Sequence(list.map(exprs, expand_charclasses_expr), code)
    grammar.Choice(exprs) ->
      out.Choice(list.map(exprs, expand_charclasses_expr))
  }
}

fn expand_charclasses_prim(prim: grammar.Primary) -> out.Expression {
  case prim {
    grammar.Atomic(grammar.Terminal(kind: grammar.CharacterClass(entries))) -> {
      entries
      |> list.flat_map(expand_entry)
      |> out.Choice
    }
    grammar.Assert(expr) ->
      out.Primary(out.Assert(expand_charclasses_expr(expr)))
    grammar.Deny(expr) ->
      out.Primary(out.Deny(expand_charclasses_expr(expr)))
    grammar.Optional(expr) ->
      out.Primary(out.Optional(expand_charclasses_expr(expr)))
    grammar.ZeroOrMore(expr) ->
      out.Primary(out.ZeroOrMore(expand_charclasses_expr(expr)))
    grammar.OneOrMore(expr) ->
      out.Primary(out.OneOrMore(expand_charclasses_expr(expr)))
    grammar.Labeled(expr:, binding:) ->
      out.Primary(out.Labeled(expand_charclasses_expr(expr), binding))
    grammar.Atomic(grammar.Terminal(kind: grammar.Anything)) -> out.Primary(out.Atomic(out.Terminal(kind: out.Anything)))
    grammar.Atomic(grammar.Terminal(kind: grammar.String(str:))) -> out.Primary(out.Atomic(out.Terminal(kind: out.String(str:))))
    grammar.Atomic(grammar.Nonterminal(name:)) -> out.Primary(out.Atomic(out.Nonterminal(name:)))
  }
}

fn expand_entry(
  entry: grammar.CharacterClassEntry,
) -> List(out.Expression) {
  case entry {
    grammar.SingleCharacter(char:) -> [
      out.Primary(
        out.Atomic(out.Terminal(kind: out.String(char))),
      ),
    ]
    grammar.CharacterRange(start:, end:) -> {
      let assert [start] = string.to_utf_codepoints(start)
      let assert [end] = string.to_utf_codepoints(end)
      let start = string.utf_codepoint_to_int(start)
      let end = string.utf_codepoint_to_int(end)
      use acc, cp <- int.range(from: start, to: end + 1, with: [])
      let assert Ok(cp) = string.utf_codepoint(cp)
      [
        out.Primary(
          out.Atomic(
            out.Terminal(
              kind: out.String(string.from_utf_codepoints([cp])),
            ),
          ),
        ),
        ..acc
      ]
    }
  }
}
