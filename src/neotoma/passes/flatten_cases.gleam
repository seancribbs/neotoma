//// Flattens nested case expressions that share the same subject

import gleam/list
import neotoma/ir/mini_erl as a

pub fn flatten_cases(input: List(a.Form)) -> List(a.Form) {
  use form <- list.map(input)
  case form {
    a.Function(clause:, ..) ->
      a.Function(..form, clause: flatten_cases_funclause(clause))
    _ -> form
  }
}

fn flatten_cases_funclause(clause: a.FunctionClause) -> a.FunctionClause {
  a.FunctionClause(..clause, body: flatten_cases_body(clause.body))
}

fn flatten_cases_body(body: List(a.Expr)) -> List(a.Expr) {
  use expr <- list.map(body)
  case expr {
    a.Case(subject:, clauses:) ->
      a.Case(
        subject:,
        clauses: list.flat_map(clauses, promote_nested_cases(_, subject)),
      )
    _ -> expr
  }
}

fn promote_nested_cases(
  case_clause: a.CaseClause,
  subject: a.Expr,
) -> List(a.CaseClause) {
  let flattened = flatten_cases_body(case_clause.body)
  case case_clause.pattern, flattened {
    // If the parent subject and child subject are equal, this indicates choice
    // alternation, so we can flatten
    a.Ignore, [a.Case(subject: s2, clauses:)] if subject == s2 -> clauses
    _, _ -> [a.CaseClause(..case_clause, body: flattened)]
  }
}
