/// NOTE: This optimization is likely a no-op because we do not generate code
/// that would contain unused variables.
///
/// In order to validate that this is the case, we likely need some better
/// examples.
import gleam/list
import gleam/pair
import gleam/set
import neotoma/ir/mini_erl as erl

pub fn prune_unused_vars(forms: List(erl.Form)) -> List(erl.Form) {
  use form <- list.map(forms)
  case form {
    erl.Function(name:, clause:) -> {
      erl.Function(name:, clause: prune_unused_vars_fun_clause(clause))
    }
    erl.Module(name: _) | erl.Export(funs: _) | erl.ParsedForm(_) -> form
  }
}

fn prune_unused_vars_fun_clause(
  clause: erl.FunctionClause,
) -> erl.FunctionClause {
  let erl.FunctionClause(arguments:, body:) = clause
  let #(used_vars, body) = prune_unused_vars_block(body)
  let arguments = list.map(arguments, prune_unused_vars_pattern(_, used_vars))
  erl.FunctionClause(arguments:, body:)
}

fn prune_unused_vars_block(
  body: List(erl.Expr),
) -> #(set.Set(String), List(erl.Expr)) {
  body
  |> list.reverse()
  |> list.map_fold(set.new(), fn(used_vars, expr) {
    let expr = prune_unused_vars_expr(expr, used_vars)
    #(set.union(used_vars, detect_used_vars_expr(expr)), expr)
  })
  |> pair.map_second(list.reverse)
}

fn prune_unused_vars_expr(
  expr: erl.Expr,
  used_vars: set.Set(String),
) -> erl.Expr {
  case expr {
    erl.Atom(_)
    | erl.Integer(_)
    | erl.Variable(name: _, source: _)
    | erl.ParsedExpr(_)
    | erl.Binary(_) -> expr
    erl.Tuple(items) ->
      erl.Tuple(list.map(items, prune_unused_vars_expr(_, used_vars)))
    erl.ListExpr(items) ->
      erl.ListExpr(list.map(items, prune_unused_vars_expr(_, used_vars)))
    erl.Case(subject:, clauses:) ->
      erl.Case(
        subject: prune_unused_vars_expr(subject, used_vars),
        clauses: list.map(clauses, fn(clause) {
          let #(block_vars, body) = prune_unused_vars_block(clause.body)
          erl.CaseClause(
            pattern: prune_unused_vars_pattern(clause.pattern, block_vars),
            body:,
          )
        }),
      )
    erl.Apply(function:, arguments:) ->
      erl.Apply(
        function:,
        arguments: list.map(arguments, prune_unused_vars_expr(_, used_vars)),
      )
    erl.MapConstructor(fields) ->
      erl.MapConstructor(
        list.map(fields, fn(field) {
          #(
            prune_unused_vars_expr(field.0, used_vars),
            prune_unused_vars_expr(field.1, used_vars),
          )
        }),
      )
    erl.MapUpdate(target:, fields:) ->
      erl.MapUpdate(
        target: prune_unused_vars_expr(target, used_vars),
        fields: list.map(fields, fn(field) {
          #(
            prune_unused_vars_expr(field.0, used_vars),
            prune_unused_vars_expr(field.1, used_vars),
          )
        }),
      )
    erl.Infix(left:, op:, right:) ->
      erl.Infix(
        prune_unused_vars_expr(left, used_vars),
        op,
        prune_unused_vars_expr(right, used_vars),
      )
    // TODO: If the Match results in the LHS being Ignore, we should remove the whole call
    erl.Match(left:, right:) ->
      erl.Match(
        prune_unused_vars_pattern(left, used_vars),
        prune_unused_vars_expr(right, used_vars),
      )
    erl.Block(exprs) -> {
      let #(_, exprs) = prune_unused_vars_block(exprs)
      erl.Block(exprs)
    }
    erl.Cons(head, tail) ->
      erl.Cons(
        prune_unused_vars_expr(head, used_vars),
        prune_unused_vars_expr(tail, used_vars),
      )
  }
}

fn prune_unused_vars_pattern(
  pattern: erl.Pattern,
  used_vars: set.Set(String),
) -> erl.Pattern {
  case pattern {
    erl.AtomPattern(_)
    | erl.Ignore
    | erl.VariablePattern(name: _, source: erl.User) -> pattern
    erl.VariablePattern(name:, source: erl.Generated) -> {
      case set.contains(used_vars, name) {
        True -> pattern
        False -> erl.Ignore
      }
    }
    erl.TuplePattern(items) -> {
      items
      |> list.map(prune_unused_vars_pattern(_, used_vars))
      |> erl.TuplePattern
    }
    erl.MapPattern(fields) -> {
      fields
      |> list.map(fn(field) {
        #(
          prune_unused_vars_pattern(field.0, used_vars),
          prune_unused_vars_pattern(field.1, used_vars),
        )
      })
      |> erl.MapPattern
    }
    erl.BinaryPattern(fields) -> {
      fields
      |> list.map(fn(field) {
        case field {
          erl.BinaryStringField(string: _)
          | erl.BinaryVariable(source: erl.User, ..) -> field
          erl.BinaryVariable(name:, types: _, source: erl.Generated) -> {
            case set.contains(used_vars, name) {
              True -> field
              False -> erl.BinaryVariable(..field, name: "_")
            }
          }
        }
      })
      |> erl.BinaryPattern
    }
  }
}

fn detect_used_vars_expr(expr: erl.Expr) -> set.Set(String) {
  case expr {
    erl.Atom(_) | erl.Integer(_) | erl.ParsedExpr(_) -> set.new()
    erl.Variable(name:, source: _) -> set.from_list([name])
    erl.Tuple(items) | erl.ListExpr(items) | erl.Block(items) ->
      list.fold(items, set.new(), fn(acc, expr) {
        set.union(acc, detect_used_vars_expr(expr))
      })
    erl.Binary(fields) ->
      list.fold(fields, set.new(), fn(acc, field) {
        set.union(acc, detect_used_vars_binary_field(field))
      })
    erl.Case(subject:, clauses:) -> {
      list.fold(clauses, detect_used_vars_expr(subject), fn(acc, clause) {
        list.fold(
          clause.body,
          set.union(acc, detect_used_vars_pattern(clause.pattern)),
          fn(acc, expr) { set.union(acc, detect_used_vars_expr(expr)) },
        )
      })
    }
    erl.Apply(function: _, arguments:) ->
      list.fold(arguments, set.new(), fn(acc, expr) {
        set.union(acc, detect_used_vars_expr(expr))
      })
    erl.MapConstructor(fields) ->
      list.fold(fields, set.new(), fn(acc, field) {
        acc
        |> set.union(detect_used_vars_expr(field.0))
        |> set.union(detect_used_vars_expr(field.1))
      })
    erl.MapUpdate(target:, fields:) ->
      list.fold(fields, detect_used_vars_expr(target), fn(acc, field) {
        acc
        |> set.union(detect_used_vars_expr(field.0))
        |> set.union(detect_used_vars_expr(field.1))
      })
    erl.Infix(left:, op: _, right:) ->
      set.union(detect_used_vars_expr(left), detect_used_vars_expr(right))
    // TODO: Do we need to distinguish between bare variable patterns and other
    // kinds of patterns here? e.g. memoization code generates map patterns to
    // get the offset from the position map
    erl.Match(left: _, right:) -> detect_used_vars_expr(right)
    erl.Cons(head, tail) ->
      set.union(detect_used_vars_expr(head), detect_used_vars_expr(tail))
  }
}

fn detect_used_vars_binary_field(field: erl.BinaryField) -> set.Set(String) {
  case field {
    erl.BinaryStringField(string: _) -> set.new()
    erl.BinaryVariable(name:, types: _, source: _) -> set.from_list([name])
  }
}

fn detect_used_vars_pattern(pattern: erl.Pattern) -> set.Set(String) {
  case pattern {
    erl.Ignore | erl.AtomPattern(_) -> set.new()
    erl.TuplePattern(items) ->
      list.fold(items, set.new(), fn(acc, item) {
        set.union(acc, detect_used_vars_pattern(item))
      })
    erl.VariablePattern(name:, source: _) -> set.from_list([name])
    erl.BinaryPattern(fields) ->
      list.fold(fields, set.new(), fn(acc, field) {
        set.union(acc, detect_used_vars_binary_field(field))
      })
    erl.MapPattern(fields) ->
      list.fold(fields, set.new(), fn(acc, field) {
        acc
        |> set.union(detect_used_vars_pattern(field.0))
        |> set.union(detect_used_vars_pattern(field.1))
      })
  }
}
