# Project plan

- [X] Simple terminals (string, "any character")
- [X] Sequence and ordered-choice
- [X] Positive/negative lookahead
- [X] Optional
- [X] Kleene expansion
- [X] Character classes
  - [X] Simple expansion to choice
  - [X] Transformation into internal "switch" (see below)
  - [X] Eliminate character class from IR after they are expanded
- [ ] Left-recursion elimination and/or prohibition
  - [X] Simple left recursion
  - [X] Prohibit indirect left-recursion
  - [ ] [Grow-LR algorithm](https://web.cs.ucla.edu/~todd/research/pepm08.pdf)
- [ ] Optimizations
  - [X] Grammar simplification
    - [X] Peephole 
      - [X] Flatten redundant sequences and choices (only one participant)
      - [X] Flatten direct nesting of sequences and choices (seq-in-seq or choice-in-choice)
      - [X] Left-factor choices between direct terminals with shared prefixes into "Switch" operator
    - [X] Eliminate redundant rules generated from Kleene expansion
    - [X] Inline simple, non-recursive non-terminals
  - [X] Memoization analysis and virtual inlining
- [X] Position tracking
- [X] Memoization table
      `#{ {NT, Offset} => {ok, {Result, Remainder, Position}} | {error, no_match} }`
      `#{ {NT, Offset} => {Result, Position} | {error, no_match} }` (manually advance input by byte-slice the head off)
- [X] Erlang code generation
  - [X] Detect collisions between rule names and built-in functions, adjust the rulenames as needed
  - [ ] Generate `file` function, use `erl_prim_file` as `confparse.peg` suggests.
  
        % -spec file(file:name()) -> any().
        % file(Filename) ->
        %     AbsFilename = filename:absname(Filename),
        %     case erl_prim_loader:get_file(AbsFilename) of
        %         {ok, Bin, _} -> parse(Bin);
        %         error -> {error, undefined}
        %     end.
- [ ] Code support
  - [-] Top-level code
    - [ ] Support pre-processor directives (defines, includes, etc)
  - [-] User-defined sub-expression bindings ("labels->variables")\
    - [ ] Check that user-supplied variables/labels don't start with `_`
  - [X] User-defined result-evaluation ("code blocks")
  - [X] Code generation for included transformations
    - [X] Kleene expansion (cons operations)
    - [X] LR-elimination (preserve left-associativity by lifting)
- [ ] Command-line API
  - [ ] Simple positional argument(s) for input file
  - [ ] Accept Erlang compiler options (options as arguments or env variables)
  - [ ] Bootstrap!!
    - [ ] Hand-code the grammar as data-structures
    - [ ] Generate a parser from the data
    - [ ] Pretty-print the data-structures back into the concrete grammar
    - [ ] Parse the pretty-printed grammar
    - [ ] Ensure clean roundtrips
    - [ ] Use the generated parser as the front-end

# Bugs from WIP code

- [X] From episode 7: Recursion elimination does not call the tail in the tail
  rule, meaning we only "recurse" at most once.
- [X] Code generation for deep case expressions (many choices) results in non-unique variable names and warnings like `Warning: variable '_Remainder2' is already bound. If you mean to ignore this value, use '_' or a different underscore-prefixed name`

# Future optimizations/transformations

## `mini_erl` IR

- [X] `case` clauses matching `_` that contain `case` expressions with the same
  subject can be flattened/inlined into the parent `case` expression. This could
  be applied recursively to get the "switch" construct "for free".

```erlang
%% a <- "todo" / "do_this" b / "done";
%% b <- "doing";

case Input of
    <<"todo", Rest/bytes>> -> ...
    _ -> case Input of
            <<"do_this", Rest/bytes>> -> 
                %% advance input
                case b(Rest, Position, Memo) of
                %...
            _ -> case Input of 
                    <<"done", Rest/bytes>> ->

                        %%%
                        %%% 

case Input of
    <<"todo", Rest/bytes>> -> %% ...
    <<"do_this", Rest/bytes>> -> 
        case b(Rest, Position, Memo) % ...
    <<"done", Rest/bytes>> -> %% ...
end
```

```erlang
case Input of 
    Something -> 
        %% ...
        ok; 
    _ -> case Input of 
            SomethingElse -> 
                %% ...
                ok;
            _ -> {error, no_match}
        %% some clauses
    end
end.

%% Becomes:
case Input of
    Something -> ok;
    SomethingElse -> ok;
    _ -> {error, no_match}
end
```

Requirements:

1. The body of the case clause contains another case with the same subject
2. The patterns in the inner-case of the candidate clause are not equivalent with a clause in the outer case

- [X] Dataflow analysis: find which variable bindings in patterns are used
  in-scope and promote them to real variables, replacing unused with simple
  ignores instead of underscored names. Will help cut down on unused variable
  warnings. For position advancement in the cases of zero-width lookahead, we
  can discard the fresh variable and call entirely.

```erlang
%% Remove this from generated code
_ = advance_position(Binary, Position)
```
