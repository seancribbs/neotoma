import gleam/int
import gleam/list
import gleam/option
import gleam/set
import neotoma/code
import neotoma/ir/mini_erl as a
import neotoma/ir/norep_code as g
import neotoma/reserved.{advance_fun_name}

pub type SuccessCont =
  fn(a.Expr, String, String, String) -> List(a.Expr)

pub type FailCont =
  fn(String) -> List(a.Expr)

pub fn generate_abstract_rule_functions(
  grammar: g.Grammar,
  memos: set.Set(String),
) -> List(a.Form) {
  list.map(grammar.rules, generate_rule(_, memos))
}

pub fn generate_rule(
  definition: g.Definition,
  memos: set.Set(String),
) -> a.Form {
  let inner =
    generate_expression(
      definition.expr,
      [#("_Input", "_Position", "_Memo")],
      default_success,
      default_failure,
    )
  let wrapper = case set.contains(memos, definition.name) {
    True -> {
      let nt = a.Atom(definition.name)

      [
        a.Match(
          a.MapPattern([
            #(
              a.AtomPattern("offset"),
              a.VariablePattern("_Offset", a.Generated),
            ),
          ]),
          a.Variable("_Position", a.Generated),
        ),
        a.Case(a.Variable("_Memo", a.Generated), [
          // #{ {'temp', Offset} := {ok, {MemoResult, MemoRemainder, MemoPosition}} } ->
          //    {ok, {MemoResult, MemoRemainder, MemoPosition, Memo}};
          a.CaseClause(
            a.MapPattern([
              #(
                a.TuplePattern([
                  a.AtomPattern(definition.name),
                  a.VariablePattern("_Offset", a.Generated),
                ]),
                a.TuplePattern([
                  a.AtomPattern("ok"),
                  a.TuplePattern([
                    a.VariablePattern("_MemoResult", a.Generated),
                    a.VariablePattern("_MemoRemainder", a.Generated),
                    a.VariablePattern("_MemoPosition", a.Generated),
                  ]),
                ]),
              ),
            ]),
            [
              a.Tuple([
                a.Atom("ok"),
                a.Tuple([
                  a.Variable("_MemoResult", a.Generated),
                  a.Variable("_MemoRemainder", a.Generated),
                  a.Variable("_MemoPosition", a.Generated),
                  a.Variable("_Memo", a.Generated),
                ]),
              ]),
            ],
          ),
          a.CaseClause(
            a.MapPattern([
              #(
                a.TuplePattern([
                  a.AtomPattern(definition.name),
                  a.VariablePattern("_Offset", a.Generated),
                ]),
                a.TuplePattern([
                  a.AtomPattern("error"),
                  a.VariablePattern("_MemoError", a.Generated),
                ]),
              ),
            ]),
            [
              a.Tuple([
                a.Atom("error"),
                a.Tuple([
                  a.Variable("_MemoError", a.Generated),
                  a.Variable("_Memo", a.Generated),
                ]),
              ]),
            ],
          ),
          a.CaseClause(a.Ignore, [
            a.Match(
              a.VariablePattern("_ParseResult", a.Generated),
              a.Block(inner),
            ),
            a.Case(a.Variable("_ParseResult", a.Generated), [
              a.CaseClause(
                a.TuplePattern([
                  a.AtomPattern("ok"),
                  a.TuplePattern([
                    a.VariablePattern("_ParseValue", a.Generated),
                    a.VariablePattern("_ParseRemainder", a.Generated),
                    a.VariablePattern("_ParsePosition", a.Generated),
                    a.VariablePattern("_ParseMemo", a.Generated),
                  ]),
                ]),
                [
                  a.Tuple([
                    a.Atom("ok"),
                    a.Tuple([
                      a.Variable("_ParseValue", a.Generated),
                      a.Variable("_ParseRemainder", a.Generated),
                      a.Variable("_ParsePosition", a.Generated),
                      a.MapUpdate(a.Variable("_ParseMemo", a.Generated), [
                        #(
                          a.Tuple([
                            nt,
                            a.Variable("_Offset", a.Generated),
                          ]),
                          a.Tuple([
                            a.Atom("ok"),
                            a.Tuple([
                              a.Variable("_ParseValue", a.Generated),
                              a.Variable("_ParseRemainder", a.Generated),
                              a.Variable("_ParsePosition", a.Generated),
                            ]),
                          ]),
                        ),
                      ]),
                    ]),
                  ]),
                ],
              ),
              a.CaseClause(
                a.TuplePattern([
                  a.AtomPattern("error"),
                  a.TuplePattern([
                    a.VariablePattern("_ParseError", a.Generated),
                    a.VariablePattern("_ParseMemo", a.Generated),
                  ]),
                ]),
                [
                  a.Tuple([
                    a.Atom("error"),
                    a.Tuple([
                      a.Variable("_ParseError", a.Generated),
                      a.MapUpdate(a.Variable("_ParseMemo", a.Generated), [
                        #(
                          a.Tuple([
                            nt,
                            a.Variable("_Offset", a.Generated),
                          ]),
                          a.Tuple([
                            a.Atom("error"),
                            a.Variable("_ParseError", a.Generated),
                          ]),
                        ),
                      ]),
                    ]),
                  ]),
                ],
              ),
            ]),
          ]),
        ]),
      ]
    }
    False -> inner
  }
  a.Function(
    definition.name,
    a.FunctionClause(
      [
        a.VariablePattern("_Input", a.Generated),
        a.VariablePattern("_Position", a.Generated),
        a.VariablePattern("_Memo", a.Generated),
      ],
      wrapper,
    ),
  )
}

fn default_success(value, remainder, position, memo) {
  [
    a.Tuple([
      a.Atom("ok"),
      a.Tuple([
        value,
        a.Variable(remainder, a.Generated),
        a.Variable(position, a.Generated),
        a.Variable(memo, a.Generated),
      ]),
    ]),
  ]
}

fn default_failure(memo) {
  [
    a.Tuple([
      a.Atom("error"),
      a.Tuple([a.Atom("no_match"), a.Variable(memo, a.Generated)]),
    ]),
  ]
}

pub fn generate_expression(
  expr: g.Expression,
  input_stack: List(#(String, String, String)),
  success: SuccessCont,
  failure: FailCont,
) -> List(a.Expr) {
  case expr {
    g.Primary(p) -> generate_primary(p, input_stack, success, failure)
    g.Sequence(list, code) -> {
      let success =
        code
        |> option.map(fn(parsed_code) {
          fn(_values, remainder, position, memo) {
            case parsed_code {
              code.Parsed(parsed) ->
                success(a.ParsedExpr(parsed), remainder, position, memo)
              code.GeneratedCode(generated) ->
                success(generated, remainder, position, memo)
            }
          }
        })
        |> option.unwrap(success)
      generate_sequence(list, input_stack, success, failure)
    }
    g.Choice(choices) -> generate_choice(choices, input_stack, success, failure)
  }
}

pub fn generate_choice(
  choices: List(g.Expression),
  input_stack: List(#(String, String, String)),
  success: SuccessCont,
  failure: FailCont,
) -> List(a.Expr) {
  let assert [#(input, position, memo), ..] = input_stack
  case choices {
    [] -> failure(memo)
    [choice] -> generate_expression(choice, input_stack, success, failure)
    [first, ..rest] -> {
      // case first() of
      //   {ok, result} -> {ok, result};
      //   {error, _} ->
      //      case ... of
      //      %% ...
      // end
      let failure: FailCont = fn(new_memo) {
        generate_choice(
          rest,
          [#(input, position, new_memo), ..input_stack],
          success,
          failure,
        )
      }
      generate_expression(first, input_stack, success, failure)
    }
  }
}

pub fn generate_sequence(
  sequence: List(g.Expression),
  input_stack: List(#(String, String, String)),
  success: SuccessCont,
  failure: FailCont,
) -> List(a.Expr) {
  let assert [#(_, _, memo), ..] = input_stack
  case sequence {
    [] -> failure(memo)
    [item] -> {
      let success: SuccessCont = fn(value, remainder, position, memo) {
        // {ok, {[a, b, c, d], remainder, position, memo}}
        // [a, b, c, d]
        // [b, c, d]
        // [c, d] <-- [_, d], remainder5
        // [d]
        success(a.ListExpr([value]), remainder, position, memo)
      }
      generate_expression(item, input_stack, success, failure)
    }
    [first, ..rest] -> {
      // case first() of
      //   {ok, the_thing} ->
      //      case ... of
      //      %% ...
      //   {error, _} = Err ->
      //      Err
      // end
      let expr_success: SuccessCont = fn(value, remainder, position, new_memo) {
        let seq_success = fn(seq_value, seq_remainder, seq_position, seq_memo) {
          let assert a.ListExpr(values) = seq_value
          success(
            a.ListExpr([value, ..values]),
            seq_remainder,
            seq_position,
            seq_memo,
          )
        }
        generate_sequence(
          rest,
          [#(remainder, position, new_memo), ..input_stack],
          seq_success,
          failure,
        )
      }
      generate_expression(first, input_stack, expr_success, failure)
    }
  }
}

fn generate_primary(
  p: g.Primary,
  input_stack: List(#(String, String, String)),
  success: SuccessCont,
  failure: FailCont,
) -> List(a.Expr) {
  let assert [#(input, position, memo), ..] = input_stack
  case p {
    g.Atomic(a) -> generate_atomic(a, input_stack, success, failure)
    g.Assert(expr) -> {
      // When the expression succeeds, restore the input to the original position
      let success: SuccessCont = fn(_result, _remainder, _position, assert_memo) {
        success(a.Binary([]), input, position, assert_memo)
      }
      generate_expression(expr, input_stack, success, failure)
    }
    g.Deny(expr) -> {
      // When the expression fails, restore the input to the original position and continue
      let new_failure: FailCont = fn(deny_memo) {
        success(a.Binary([]), input, position, deny_memo)
      }
      let new_success: SuccessCont = fn(
        _result,
        _remainder,
        _position,
        deny_memo,
      ) {
        failure(deny_memo)
      }
      generate_expression(expr, input_stack, new_success, new_failure)
    }
    g.Optional(expr) -> {
      let failure: FailCont = fn(optional_memo) {
        success(a.Atom("undefined"), input, position, optional_memo)
      }
      generate_expression(expr, input_stack, success, failure)
    }
    g.Labeled(expr, binding) -> {
      let source = case binding {
        "_" <> _ -> a.Generated
        _ -> a.User
      }
      let success: SuccessCont = fn(result, remainder, position, memo) {
        [
          a.Block([
            a.Match(a.VariablePattern(binding, source), result),
            ..success(a.Variable(binding, source), remainder, position, memo)
          ]),
        ]
      }
      generate_expression(expr, input_stack, success, failure)
    }
    g.Switch(cases) -> {
      let remainder = fresh_variable("_Remainder", input_stack)
      let new_position = fresh_variable("_Position", input_stack)
      let clauses = {
        use c <- list.map(cases)
        let #(str, code) = c
        let success =
          code
          |> option.map(fn(parsed_code) {
            fn(_values, remainder, position, memo) {
              case parsed_code {
                code.Parsed(parsed) ->
                  success(a.ParsedExpr(parsed), remainder, position, memo)
                code.GeneratedCode(generated) ->
                  success(generated, remainder, position, memo)
              }
            }
          })
          |> option.unwrap(success)
        a.CaseClause(
          a.BinaryPattern([
            a.BinaryStringField(str),
            a.BinaryVariable(
              name: remainder,
              types: [a.Bytes],
              source: a.Generated,
            ),
          ]),
          [
            a.Match(
              a.VariablePattern(new_position, a.Generated),
              a.Apply(a.LocalFunction(advance_fun_name), [
                a.Binary([a.BinaryStringField(str)]),
                a.Variable(position, a.Generated),
              ]),
            ),
            ..success(
              a.Binary([a.BinaryStringField(str)]),
              remainder,
              new_position,
              memo,
            )
          ],
        )
      }
      [
        a.Case(
          subject: a.Variable(input, a.Generated),
          clauses: list.append(clauses, [a.CaseClause(a.Ignore, failure(memo))]),
        ),
      ]
    }
  }
}

fn generate_atomic(
  atomic: g.Atomic,
  input_stack: List(#(String, String, String)),
  success: SuccessCont,
  failure: FailCont,
) -> List(a.Expr) {
  let assert [input, ..] = input_stack
  let remainder = fresh_variable("_Remainder", input_stack)
  let position = fresh_variable("_Position", input_stack)
  let memo = fresh_variable("_Memo", input_stack)
  let error = fresh_variable("_Error", input_stack)
  let input_stack = [#(remainder, position, memo), ..input_stack]

  case atomic {
    g.Nonterminal(name:) -> {
      let result = fresh_variable("_Result", input_stack)

      // case Name(Input, Position, Memo) of
      //   {ok, {Result, Remainder2, Position2, Memo2}} ->
      //      %% success(Result, Remainder, Position, Memo)
      //      {ok, {Result, Remainder2, Position2, Memo2}};
      //   {error, {Error, Memo2}} ->
      //      %% failure()
      //      {error, {Error, Memo2}}
      // end
      [
        a.Case(
          subject: a.Apply(function: a.LocalFunction(name), arguments: [
            a.Variable(input.0, a.Generated),
            a.Variable(input.1, a.Generated),
            a.Variable(input.2, a.Generated),
          ]),
          clauses: [
            a.CaseClause(
              a.TuplePattern([
                a.AtomPattern("ok"),
                a.TuplePattern([
                  a.VariablePattern(result, a.Generated),
                  a.VariablePattern(remainder, a.Generated),
                  a.VariablePattern(position, a.Generated),
                  a.VariablePattern(memo, a.Generated),
                ]),
              ]),
              success(
                a.Variable(result, a.Generated),
                remainder,
                position,
                memo,
              ),
            ),
            a.CaseClause(
              a.TuplePattern([
                a.AtomPattern("error"),
                a.TuplePattern([
                  a.VariablePattern(error, a.Generated),
                  a.VariablePattern(memo, a.Generated),
                ]),
              ]),
              failure(memo),
            ),
          ],
        ),
      ]
    }
    g.Terminal(kind: g.Anything) -> {
      let char = fresh_variable("_Char", input_stack)
      [
        // case Input of
        //    <<Char/utf8, Remainder/bytes>> ->
        //       %% success(..., remainder, position)
        //       Position1 = advance_position___(<<Char/utf8>>, Position),
        //       {ok, {<<Char/utf8>>, Remainder, Position1, Memo}};
        //    <<>> ->
        //       %% failure()
        //       {error, {no_match, Memo}}
        // end
        a.Case(subject: a.Variable(input.0, a.Generated), clauses: [
          a.CaseClause(
            a.BinaryPattern([
              a.BinaryVariable(name: char, types: [a.Utf8], source: a.Generated),
              a.BinaryVariable(
                name: remainder,
                types: [a.Bytes],
                source: a.Generated,
              ),
            ]),
            [
              a.Match(
                a.VariablePattern(position, a.Generated),
                a.Apply(a.LocalFunction(advance_fun_name), [
                  a.Binary([
                    a.BinaryVariable(
                      name: char,
                      types: [a.Utf8],
                      source: a.Generated,
                    ),
                  ]),
                  a.Variable(input.1, a.Generated),
                ]),
              ),
              ..success(
                a.Binary([
                  a.BinaryVariable(
                    name: char,
                    types: [a.Utf8],
                    source: a.Generated,
                  ),
                ]),
                remainder,
                position,
                input.2,
              )
            ],
          ),
          a.CaseClause(a.BinaryPattern([]), failure(input.2)),
        ]),
      ]
    }
    g.Terminal(kind: g.String(str:)) -> {
      // case Input of
      //    <<"str", Remainder/bytes>> ->
      //       %% success(..., remainder)
      //       {ok, {<<"str">>, Remainder}};
      //    _ ->
      //       %% failure()
      //       {error, no_match}
      // end
      [
        a.Case(subject: a.Variable(input.0, a.Generated), clauses: [
          a.CaseClause(
            a.BinaryPattern([
              a.BinaryStringField(str),
              a.BinaryVariable(
                name: remainder,
                types: [a.Bytes],
                source: a.Generated,
              ),
            ]),
            [
              a.Match(
                a.VariablePattern(position, a.Generated),
                a.Apply(a.LocalFunction(advance_fun_name), [
                  a.Binary([a.BinaryStringField(str)]),
                  a.Variable(input.1, a.Generated),
                ]),
              ),
              ..success(
                a.Binary([a.BinaryStringField(str)]),
                remainder,
                position,
                input.2,
              )
            ],
          ),
          a.CaseClause(a.Ignore, failure(input.2)),
        ]),
      ]
    }
    g.Epsilon -> {
      success(a.ListExpr([]), input.0, input.1, input.2)
    }
  }
}

fn fresh_variable(prefix: String, stack: List(a)) -> String {
  let counter = list.length(stack) + 1
  prefix <> int.to_string(counter)
}
