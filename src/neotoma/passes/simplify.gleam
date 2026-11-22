import gleam/list
import gleam/option
import gleam/string
import neotoma/code
import neotoma/ir/norep as g
import neotoma/ir/switch_op as out

pub fn simplify(g: g.Grammar) -> out.Grammar {
  g
  |> translate
  |> fixpoint(simplify_grammar)
}

fn translate(grammar: g.Grammar) -> out.Grammar {
  grammar.rules
  |> list.map(translate_rule)
  |> out.Grammar(
    name: grammar.name,
    rules: _,
    top_level_code: grammar.top_level_code,
  )
}

fn translate_rule(definition: g.Definition) -> out.Definition {
  out.Definition(name: definition.name, expr: translate_expr(definition.expr))
}

fn translate_expr(expr: g.Expression) -> out.Expression {
  case expr {
    g.Primary(primary:) -> out.Primary(translate_primary(primary))
    g.Sequence(exprs:, code:) ->
      out.Sequence(exprs: list.map(exprs, translate_expr), code:)
    g.Choice(alts) -> out.Choice(list.map(alts, translate_expr))
  }
}

fn translate_primary(primary: g.Primary) -> out.Primary {
  case primary {
    g.Atomic(atomic) -> {
      case atomic {
        g.Nonterminal(name:) -> out.Nonterminal(name)
        g.Terminal(kind: g.Anything) -> out.Terminal(out.Anything)
        g.Terminal(kind: g.String(str:)) -> out.Terminal(out.String(str))
        g.Terminal(kind: g.CharacterClass(chars: _)) ->
          panic as "character classes weren't expanded"
        g.Epsilon -> out.Epsilon
      }
      |> out.Atomic
    }
    g.Assert(expr) -> out.Assert(translate_expr(expr))
    g.Deny(expr) -> out.Deny(translate_expr(expr))
    g.Optional(expr) -> out.Optional(translate_expr(expr))
    g.Labeled(expr, label) -> out.Labeled(translate_expr(expr), label)
  }
}

fn simplify_grammar(grammar: out.Grammar) -> out.Grammar {
  grammar
  |> generate_switches()
  // Peephole optimization 1: flatten redundant sequences and choices
  |> flatten_grammar()
  // collapse()
  |> inline()
}

fn generate_switches(grammar: out.Grammar) -> out.Grammar {
  let rules = list.map(grammar.rules, generate_switches_rule)
  out.Grammar(..grammar, rules:)
}

fn generate_switches_rule(definition: out.Definition) -> out.Definition {
  out.Definition(..definition, expr: generate_switches_expr(definition.expr))
}

fn generate_switches_expr(expr: out.Expression) -> out.Expression {
  case expr {
    out.Primary(primary:) -> out.Primary(generate_switches_primary(primary))
    out.Sequence(exprs:, code:) ->
      out.Sequence(exprs: list.map(exprs, generate_switches_expr), code:)
    // Degenerate case of only one terminal inside a choice
    out.Choice([alt]) -> alt
    out.Choice(alts) -> {
      case list.try_map(alts, try_convert_to_switch) {
        // 1. all of the alternatives are terminals (strings), convert to switch
        Ok(ops) ->
          ops
          |> sort_switch_ops
          |> out.Switch
          |> out.Primary
        // 2. one of them is not a terminal string, recurse
        Error(_) -> out.Choice(list.map(alts, generate_switches_expr))
      }
    }
  }
}

@internal
pub fn sort_switch_ops(
  ops: List(#(String, option.Option(code.Code))),
) -> List(#(String, option.Option(code.Code))) {
  list.sort(ops, fn(a, b) { string.compare(b.0, a.0) })
}

fn generate_switches_primary(primary: out.Primary) -> out.Primary {
  case primary {
    out.Atomic(_) | out.Switch(_) -> primary
    out.Assert(expr) -> out.Assert(generate_switches_expr(expr))
    out.Deny(expr) -> out.Deny(generate_switches_expr(expr))
    out.Optional(expr) -> out.Optional(generate_switches_expr(expr))
    out.Labeled(expr, label) -> out.Labeled(generate_switches_expr(expr), label)
  }
}

fn try_convert_to_switch(
  expr: out.Expression,
) -> Result(#(String, option.Option(code.Code)), Nil) {
  case expr {
    out.Sequence(
      exprs: [out.Primary(out.Atomic(out.Terminal(out.String(str))))],
      code:,
    ) -> Ok(#(str, code))
    out.Primary(out.Atomic(out.Terminal(out.String(str)))) ->
      Ok(#(str, option.None))
    _ -> Error(Nil)
  }
}

fn flatten_grammar(grammar: out.Grammar) -> out.Grammar {
  out.Grammar(..grammar, rules: list.map(grammar.rules, flatten_definition))
}

fn flatten_definition(definition: out.Definition) -> out.Definition {
  out.Definition(..definition, expr: flatten_expr(definition.expr))
}

fn flatten_expr(expr: out.Expression) -> out.Expression {
  case expr {
    // Eliminate useless sequencing
    out.Sequence([item], option.None) -> flatten_expr(item)
    out.Sequence(items, code) ->
      items
      |> list.map(flatten_expr)
      |> list.flat_map(flatten_sequence)
      // Flatten sequence-in-sequence
      |> out.Sequence(code)
    // Eliminate redundant choice
    out.Choice([alt]) -> flatten_expr(alt)
    out.Choice(alts) ->
      alts
      |> list.map(flatten_expr)
      |> list.flat_map(flatten_choice)
      // Flatten choice-in-choice
      |> out.Choice

    out.Primary(prim) -> out.Primary(flatten_primary(prim))
  }
}

// Flattens direct nesting of choice-in-choice to single
fn flatten_choice(expression: out.Expression) -> List(out.Expression) {
  case expression {
    out.Choice(choices) -> choices
    _ -> [expression]
  }
}

// Flattens direct nesting of sequence-in-sequence to single sequence
fn flatten_sequence(expression: out.Expression) -> List(out.Expression) {
  case expression {
    out.Sequence(items, option.None) -> items
    _ -> [expression]
  }
}

fn flatten_primary(prim: out.Primary) -> out.Primary {
  case prim {
    out.Assert(expr) -> out.Assert(flatten_expr(expr))
    out.Deny(expr) -> out.Deny(flatten_expr(expr))
    out.Optional(expr) -> out.Optional(flatten_expr(expr))
    out.Labeled(expr, binding) -> out.Labeled(flatten_expr(expr), binding)
    _atomic -> prim
  }
}

/// Inline all nonterminals that are only referenced once in a grammar. Also
/// eliminates any nonterminals not referenced anywhere except perhaps in their
/// own rule.
fn inline(grammar: out.Grammar) -> out.Grammar {
  let assert [_top, ..rest] = grammar.rules
  list.fold(rest, grammar, fn(grammar, definition) {
    let references = number_of_references(grammar.rules, definition.name)
    let self_references = references_in_expr(definition.expr, definition.name)
    let size_of_rule = out.size(definition.expr)

    case references, self_references, size_of_rule {
      0, 0, _ -> {
        // Not referenced by anything, including itself. We can simply remove
        // it.
        let rules = delete_rule(grammar.rules, definition.name)
        out.Grammar(..grammar, rules:)
      }
      refs, 0, size if { refs == 1 } || { refs > 1 && size <= 2 } -> {
        // Meets qualifications of inlining: referred to only once or is
        // sufficiently small and not self-recursive.
        let rules =
          grammar.rules
          |> list.map(inline_nonterminal(_, definition))
          |> delete_rule(definition.name)
        out.Grammar(..grammar, rules:)
      }
      _, _, _ -> {
        // Do not inline if any:
        // 1) referenced more than once and size of the rule is too big
        // 2) self-recursive
        grammar
      }
    }
  })
}

fn references_in_expr(expr: out.Expression, nonterminal: String) -> Int {
  case expr {
    out.Primary(out.Atomic(out.Nonterminal(name:))) if name == nonterminal -> 1
    out.Primary(out.Atomic(_)) | out.Primary(primary: out.Switch(_)) -> 0
    out.Primary(out.Assert(expression))
    | out.Primary(out.Deny(expression))
    | out.Primary(out.Optional(expression))
    | out.Primary(out.Labeled(expression, _)) ->
      references_in_expr(expression, nonterminal)
    out.Sequence(items, _) ->
      list.fold(items, 0, fn(acc, item) {
        acc + references_in_expr(item, nonterminal)
      })
    out.Choice(alts) ->
      list.fold(alts, 0, fn(acc, item) {
        acc + references_in_expr(item, nonterminal)
      })
  }
}

fn inline_nonterminal(
  definition: out.Definition,
  to_inline: out.Definition,
) -> out.Definition {
  let expr = inline_nonterminal_into_expression(definition.expr, to_inline)
  out.Definition(..definition, expr:)
}

fn inline_nonterminal_into_expression(
  expr: out.Expression,
  to_inline: out.Definition,
) -> out.Expression {
  case expr {
    out.Primary(out.Atomic(out.Nonterminal(name:))) if name == to_inline.name ->
      to_inline.expr
    out.Primary(out.Atomic(_)) | out.Primary(primary: out.Switch(_)) -> expr
    out.Primary(out.Assert(expression)) ->
      out.Primary(
        out.Assert(inline_nonterminal_into_expression(expression, to_inline)),
      )
    out.Primary(out.Deny(expression)) ->
      out.Primary(
        out.Deny(inline_nonterminal_into_expression(expression, to_inline)),
      )
    out.Primary(out.Optional(expression)) ->
      out.Primary(
        out.Optional(inline_nonterminal_into_expression(expression, to_inline)),
      )
    out.Primary(out.Labeled(expression, binding)) ->
      out.Primary(out.Labeled(
        inline_nonterminal_into_expression(expression, to_inline),
        binding,
      ))
    out.Sequence(items, code) ->
      out.Sequence(
        list.map(items, inline_nonterminal_into_expression(_, to_inline)),
        code,
      )
    out.Choice(items) ->
      out.Choice(
        list.map(items, inline_nonterminal_into_expression(_, to_inline)),
      )
  }
}

fn delete_rule(
  rules: List(out.Definition),
  name: String,
) -> List(out.Definition) {
  list.fold_right(rules, [], fn(acc, rule) {
    case rule.name == name {
      True -> acc
      False -> [rule, ..acc]
    }
  })
}

fn number_of_references(rules: List(out.Definition), name: String) -> Int {
  list.fold(rules, 0, fn(acc, rule) {
    acc + references_in_expr(rule.expr, name)
  })
}

/// Computes a fixpoint over a function recursively
fn fixpoint(value: a, xform: fn(a) -> a) -> a {
  case xform(value) {
    new if value == new -> new
    new -> fixpoint(new, xform)
  }
}
