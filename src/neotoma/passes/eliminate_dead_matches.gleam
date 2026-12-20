import gleam/list
import neotoma/ir/mini_erl as erl

pub fn eliminate_dead_matches(forms: List(erl.Form)) -> List(erl.Form) {
  use form <- list.map(forms)
  case form {
    erl.Function(name:, clause:) -> {
      erl.Function(name:, clause: eliminate_dead_matches_fun_clause(clause))
    }
    erl.Module(name: _) | erl.Export(funs: _) | erl.ParsedForm(_) -> form
  }
}

fn eliminate_dead_matches_fun_clause(
  clause: erl.FunctionClause,
) -> erl.FunctionClause {
  clause.body
  |> list.filter_map(eliminate_dead_matches_expr)
  |> erl.FunctionClause(arguments: clause.arguments, body: _)
}

fn eliminate_dead_matches_expr(expr: erl.Expr) -> Result(erl.Expr, Nil) {
  case expr {
    // Eliminate dead matches
    erl.Match(left: erl.Ignore, right: _) -> Error(Nil)
    erl.Block(exprs) ->
      Ok(erl.Block(list.filter_map(exprs, eliminate_dead_matches_expr)))

    // Unchanged expressions
    erl.Atom(_)
    | erl.Integer(_)
    | erl.Variable(name: _, source: _)
    | erl.ParsedExpr(_)
    | erl.Binary(_) -> Ok(expr)

    // Recurse into these variants
    erl.Match(left:, right:) ->
      Ok(erl.Match(left:, right: required_expr(right)))
    erl.Tuple(items) ->
      Ok(erl.Tuple(list.map(items, fn(i) { required_expr(i) })))

    erl.ListExpr(items) ->
      Ok(erl.ListExpr(list.map(items, fn(i) { required_expr(i) })))

    erl.Case(subject:, clauses:) ->
      Ok(erl.Case(
        subject: required_expr(subject),
        clauses: clauses
          |> list.map(fn(c) {
            erl.CaseClause(
              ..c,
              body: list.filter_map(c.body, eliminate_dead_matches_expr),
            )
          }),
      ))
    erl.Apply(function:, arguments:) ->
      Ok(erl.Apply(
        function:,
        arguments: list.map(arguments, fn(a) { required_expr(a) }),
      ))
    erl.MapConstructor(fields) ->
      Ok(
        erl.MapConstructor(
          list.map(fields, fn(f) { #(required_expr(f.0), required_expr(f.1)) }),
        ),
      )
    erl.MapUpdate(target:, fields:) ->
      Ok(erl.MapUpdate(
        required_expr(target),
        list.map(fields, fn(f) { #(required_expr(f.0), required_expr(f.1)) }),
      ))
    erl.Infix(left:, op:, right:) ->
      Ok(erl.Infix(left: required_expr(left), op:, right: required_expr(right)))

    erl.Cons(head, tail) ->
      Ok(erl.Cons(required_expr(head), required_expr(tail)))
  }
}

fn required_expr(expr: erl.Expr) -> erl.Expr {
  case eliminate_dead_matches_expr(expr) {
    Ok(v) -> v
    _ -> panic as "expected an expression, but was an eliminated match"
  }
}
