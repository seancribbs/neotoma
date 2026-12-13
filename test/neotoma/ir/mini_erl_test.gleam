import birdie
import neotoma/ir/mini_erl as a
import neotoma/passes/concrete_erlang
import neotoma/syntax

pub fn abstract_form_example_test() {
  let success_branch =
    a.CaseClause(
      a.BinaryPattern([
        a.BinaryStringField("neotoma"),
        a.BinaryVariable("Rest", [a.Bytes], a.Generated),
      ]),
      [
        a.Tuple([
          a.Atom("ok"),
          a.Tuple([
            a.Binary([a.BinaryStringField("neotoma")]),
            a.Variable("Rest", a.Generated),
          ]),
        ]),
      ],
    )
  let fail_branch =
    a.CaseClause(a.VariablePattern("_", a.Generated), [
      a.Tuple([a.Atom("error"), a.Atom("no_match")]),
    ])
  let case_expr =
    a.Case(a.Variable("Input", a.Generated), [success_branch, fail_branch])
  let fun =
    a.Function(
      "g",
      a.FunctionClause([a.VariablePattern("Input", a.Generated)], [case_expr]),
    )
  let module: List(a.Form) = [
    // Module("g")
    // Export([#("string", 1)])
    // Function("string", ...)
    fun,
  ]

  module
  |> concrete_erlang.lower()
  |> syntax.format()
  |> birdie.snap("abstract_form_example_test")
}
