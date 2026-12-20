-module(neotoma_ffi).
-export([format/1, plus/0, parse_exprs/1, parse_forms/1, unicode_category/1]).

%% NOTE: Ultimately we want to use epp_dodger here so that we can handle forms
%% that are not valid Erlang syntax but are handled by the preprocessor. However,
%% in OTP 29.1.2, ram files are incompatible with io:scan_erl_forms(). This is fixed
%% in a later version of OTP.
%%
%% After resolving that incompatibility or using the workaround of a temporary file to write/read
%% from, we will still need to take details from the environment or compiler options to do
%% the preprocessing before emitting Erlang abstract format.
parse_forms(String) ->
    case unicode:characters_to_list(String, utf8) of
        Chars when is_list(Chars) ->
            parse_forms_loop(Chars, [], {1, 1}, []);
        _ -> erlang:error(badarg)
    end.

parse_forms_loop([], Acc, _, []) ->
    {ok, lists:reverse(Acc)};

parse_forms_loop(Chars, Acc, Location, Continuation) ->
    case erl_scan:tokens(Continuation, Chars, Location, []) of
        {more, Continuation1} ->
            %% We are given a complete string of forms (hopefully), so if there
            %% are no more tokens (e.g. all that remains are non-syntactic),
            %% consider this the end of input.
            parse_forms_loop(eof, Acc, Location, Continuation1);
        {done, {eof, _EndLocation}, eof} ->
            {ok, lists:reverse(Acc)};
        {done, {ok, Tokens, EndLocation}, LeftOverChars} ->
            case erl_parse:parse_form(Tokens) of
                {ok, AbsForm} ->
                    parse_forms_loop(LeftOverChars, [AbsForm|Acc], EndLocation, []);
                {error, {ErrorLocation, _, ErrorInfo}} ->
                    {error, {parser_error, convert_parser_error(ErrorInfo), convert_location(ErrorLocation)}}
            end;
        {done, {error, ErrorInfo, ErrorLocation}, _LeftOverChars} ->
            {error, {scanner_error, convert_scanner_error(ErrorInfo), convert_location(ErrorLocation)}}
    end.

format_any(T)->
    unicode:characters_to_binary(io_lib:format("~p", [T])).

convert_location({Line,Column}) ->
    {line_and_column, Line, Column};
convert_location(Line) when is_integer(Line) ->
    {line, Line}.

convert_scanner_error({_StartLoc, erl_scan, ErrorInfo}) ->
    convert_scanner_error(ErrorInfo);
convert_scanner_error({unterminated, Kind, Contents}) ->
    KF = format_any(Kind),
    CF = format_any(Contents),
    {unterminated, <<KF/binary, " ", CF/binary>>};
convert_scanner_error({Tag, T}) ->
    {Tag, format_any(T)};
convert_scanner_error(Atom) when is_atom(Atom) ->
    Atom;
convert_scanner_error(Other) ->
    {unknown, format_any(Other)}.

convert_parser_error(Error) -> unicode:characters_to_binary(Error).

parse_exprs(String) ->
    %% TODO: Pass in the location of the source snippet so that we can surface
    %% better errors
    case unicode:characters_to_list(String, utf8) of
        Chars when is_list(Chars) ->
            case erl_scan:string(Chars) of
                {ok, Tokens, Location} ->
                    Tokens2 = case lists:last(Tokens) of
                        {dot, _} -> Tokens;
                        _ -> Tokens ++ [{dot, Location}]
                    end,
                    case erl_parse:parse_exprs(Tokens2) of
                        {ok, Exprs} -> {ok, Exprs};
                        {error, {ErrorLocation, _, ErrorInfo}} ->
                            {error, {parser_error, convert_parser_error(ErrorInfo), convert_location(ErrorLocation)}}
                    end;
                {error, ErrorInfo, ErrorLocation} ->
                    {error, {scanner_error, convert_scanner_error(ErrorInfo), convert_location(ErrorLocation)}}
            end;
        Error ->
            io:format("Bad unicode string: ~p~n", [Error]),
            erlang:error(badarg)
    end.

format(Tree) ->
    Str = erl_prettypr:format(Tree, [{encoding, utf8}]),
    unicode:characters_to_binary(Str).

plus() ->
    erl_syntax:operator('+').

unicode_category(<<Char/utf8>>) ->
    {Category, Class} = unicode:category(Char),
    {Category, atom_to_binary(Class, utf8)}.
