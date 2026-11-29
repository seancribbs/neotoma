import gleam/dict
import gleam/list
import neotoma/ir/grammar as g
import neotoma/reserved

pub fn rename_rules(grammar: g.Grammar) -> g.Grammar {
  let new_names =
    grammar.rules
    |> list.map(fn(r) { #(r.name, rename_colliding_rule(r.name)) })
    |> dict.from_list()
  g.Grammar(
    ..grammar,
    rules: list.map(grammar.rules, rename_nonterminals_rule(_, new_names)),
  )
}

fn rename_nonterminals_rule(
  definition: g.Definition,
  new_names: dict.Dict(String, String),
) -> g.Definition {
  g.Definition(
    name: rename_colliding_rule(definition.name),
    expr: rename_nonterminals_expr(definition.expr, new_names),
  )
}

fn rename_nonterminals_expr(
  expr: g.Expression,
  new_names: dict.Dict(String, String),
) -> g.Expression {
  case expr {
    g.Primary(primary: g.Atomic(g.Nonterminal(name:))) -> {
      let assert Ok(new_name) = dict.get(new_names, name)
      g.Primary(primary: g.Atomic(g.Nonterminal(name: new_name)))
    }
    // ---
    g.Primary(primary: g.Atomic(g.Terminal(kind:))) ->
      g.Primary(primary: g.Atomic(g.Terminal(kind:)))
    g.Primary(primary: g.Assert(expression)) ->
      g.Primary(
        primary: g.Assert(rename_nonterminals_expr(expression, new_names)),
      )
    g.Primary(primary: g.Deny(expression)) ->
      g.Primary(
        primary: g.Deny(rename_nonterminals_expr(expression, new_names)),
      )
    g.Primary(primary: g.Optional(expression)) ->
      g.Primary(
        primary: g.Optional(rename_nonterminals_expr(expression, new_names)),
      )
    g.Primary(primary: g.ZeroOrMore(expression)) ->
      g.Primary(
        primary: g.ZeroOrMore(rename_nonterminals_expr(expression, new_names)),
      )
    g.Primary(primary: g.OneOrMore(expression)) ->
      g.Primary(
        primary: g.OneOrMore(rename_nonterminals_expr(expression, new_names)),
      )
    g.Primary(primary: g.Labeled(expr:, binding:)) ->
      g.Primary(primary: g.Labeled(
        expr: rename_nonterminals_expr(expr, new_names),
        binding:,
      ))
    g.Sequence(exprs:, code:) ->
      g.Sequence(
        exprs: list.map(exprs, rename_nonterminals_expr(_, new_names)),
        code:,
      )
    g.Choice(alts) ->
      g.Choice(list.map(alts, rename_nonterminals_expr(_, new_names)))
  }
}

fn rename_colliding_rule(name: String) -> String {
  case reserved.is_reserved_name(name) {
    True -> name <> "__"
    False -> name
  }
}
