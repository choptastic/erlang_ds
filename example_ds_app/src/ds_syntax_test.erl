-module(ds_syntax_test).
-compile({parse_transform, ds_syntax}).
-compile(nowarn_nomatch).

-export([go/0, to_atom/1, call_that_returns_d/0]).

%% Macro bodies are expanded by epp *before* the transform sees the tokens.
%% The arrow below is expanded at the call site, which is why
%% `?GET(DS, [a,b])` correctly selects ds:get_list/2 (see macro_tests/0).
-define(GET(Obj, Key), Obj->Key).

%% For testing if the syntax is used as the argument of a macro
-define(MACRO_BODY(X), X).
-define(MACRO_BODY2(Y), Y).
-define(IF_TRUE(X, Y), case X of
                            true -> Y;
                            _ -> fail
                           end).
%%-define(IF_TRUE(X, Y), Y).

-define(PRINT_FUN, io:format("...~p~n",[?FUNCTION_NAME])).

-record(rec, {field}).


go() ->
    io:format("Testing ds_syntax parse_transform...~n"),
    core_tests(),
    key_form_tests(),
    expression_position_tests(),
    control_flow_tests(),
    macro_tests(),
    macro_body_tests(),
    token_tests(),
    io:format("...Standard tests passed.~n"),
    ok.

core_tests() ->
    ?PRINT_FUN,
    DS = #{
        a=>4,
        b=>10,
        c=>45,
        d=>96,
        "string"=>"whatever",
        {tuple}=>{tuple_value},
        t=>true,
        f=>false
    },
    PL = maps:to_list(DS),
    C = c,

    10 = DS->b,
    4 = PL->a,
    45 = DS->(C),
    45 = PL->((C)),
    96 = PL->(call_that_returns_d()),
    96 = PL->(ds_syntax_test:call_that_returns_d()),
    96 = DS->(?MODULE:call_that_returns_d()),
    45 = DS->(to_atom("c")),
    45 = DS->(erlang:apply(ds_syntax_test, to_atom, ["c"])),
    "whatever" = DS->"string",
    {tuple_value} = PL->{tuple},
    "" = DS->no_key,

    [45] = PL -> [c],
    [4, 10] = DS->[a,b],
    [96] = DS->[call_that_returns_d()],
    [96] = PL->[ds_syntax_test:call_that_returns_d()],
    [96] = DS->[?MODULE:call_that_returns_d()],
    [45] = DS->[to_atom("c")],
    [45] = DS->[erlang:apply(ds_syntax_test, to_atom, ["c"])],
    [4, 10, 45, 96] = PL -> [a,b,c,d],
    [4, 10, 45, 96] = PL -> [a,b,begin ?MODULE:to_atom("c") end,call_that_returns_d()],
    [4, 10, 45, 96] = DS -> [a,b,?MODULE:to_atom([$c]),call_that_returns_d()],
    ["whatever"] = DS->["string"],
    [{tuple_value}] = DS->[{tuple}],
    [{tuple_value}, "whatever"] = DS->[{tuple}, "string"],
    true = DS->t,
    false = DS->f,
    true = (DS->t),
    false = not(DS->t),


    F1 = fun() ->
        10 = DS->b,
        4 = PL->a
    end,
    F1(),
    (fun() ->
        case true of
            true ->
                10 = DS->b,
                [45] = PL->[c]
        end
    end)(),

    %% Testing that it doesn't incorrectly mark the X-> as a lookup
    X = 1,
    case true of
        false -> ok;
        false when X==X -> ok;
        true when X==X->
            ok
    end,

    %% Same as above but with If Expressions
    Y = 2,
    if
        X==Y -> ok;
        Y==Y -> ok
    end,

    %% testing it doesn't incorrectly mark X -> in receive block
    W = receive
        nothing -> ok;
        _WW -> b
    after 10 ->
        c
    end,
    W = c,

    %% testing it doesn't incorrectly mark X -> in receive block
    J = receive
        nothing -> ok;
        _JJ -> DS->b
    after 10 ->
        DS->c
    end,
    J = DS->c,

    %% testing that it doesn't crash when looking up inside an if statement
    Z = if
        X==X -> DS->b
    end,
    10 = Z,

    %% Testing case of Var -> x is regocnized as a proper syntax line
    case x of
        _K -> x
    end,

    %% More of nesting
    case x of
        K ->
            if
                x==K->
                    DS->c
            end
    end.




%%====================================================================
%% Lookup data used by the tests below. Deliberately includes keys of
%% every form the scanner produces as a single token.
%%====================================================================
ds_data() ->
    #{
        a => 1,
        b => 2,
        c => 3,
        1 => one,
        1.5 => one_five,
        {} => empty_tuple,
        {x, y} => tuple_key,
        'quoted key' => quoted_atom,
        "string key" => string_key,
        'a->b' => arrow_in_atom,
        "a->b" => arrow_in_string,
        nested => #{inner => 5},
        nums => [1,2,3],
        bin => <<"bin">>,
        fun_val => fun() -> fun_value end,
        t_bool => true,
        f_bool => false
    }.

%%====================================================================
%% Keys: every shape a single key can take, plus the missing-key default.
%%====================================================================
key_form_tests() ->
    ?PRINT_FUN,
    DS = ds_data(),
    PL = maps:to_list(DS),

    %% atom key, from a map and from a proplist
    1 = DS->a,
    1 = PL->a,

    %% integer keys (numbers are their own token class)
    one = DS->1,
    one = PL->1,

    %% float keys
    one_five = DS->1.5,

    %% an empty tuple is a legal key
    empty_tuple = DS->{},

    %% multi-element tuple keys, with and without whitespace
    tuple_key = DS->{x,y},
    tuple_key = DS->{x, y},

    %% quoted atoms, including ones containing spaces
    quoted_atom = DS->'quoted key',

    %% strings, including ones containing spaces
    string_key = DS->"string key",

    %% a key whose *content* looks like the arrow itself
    arrow_in_atom = DS->'a->b',
    arrow_in_string = DS->"a->b",

    %% a variable as the key
    K = a,
    1 = DS->K,

    %% a parenthesized expression as the key
    one = DS->(1),

    %% missing keys return "" rather than crashing, for both types
    "" = DS->no_such_key,
    "" = PL->no_such_key,

    %% lists of keys, in declaration order
    [] = DS->[],
    [1] = DS->[a],
    [1, 2] = DS->[a,b],
    [1, ""] = DS->[a, no_such_key],
    [one, one_five, tuple_key] = DS->[1, 1.5, {x,y}],
    [""] = PL->[no_such_key],

    %% more than one lookup in a single term
    [1, 2] = [DS->a, DS->b],

    ok.

%%====================================================================
%% Places a lookup can legally appear: nested inside other expressions,
%% not just as a standalone statement.
%%====================================================================
expression_position_tests() ->
    ?PRINT_FUN,
    DS = ds_data(),

    %% as an argument to a call
    1 = id(DS->a),
    3 = add(DS->a, DS->b),

    %% inside list, tuple, and map literals
    [1, 2] = [DS->a, DS->b],
    {1, 2} = {DS->a, DS->b},
    Map = #{val => DS->a},
    #{val := 1} = Map,

    %% inside a record literal and a record update
    1 = (#rec{field = DS->a})#rec.field,
    Rec0 = #rec{field = 0},
    Rec1 = Rec0#rec{field = DS->b},
    2 = Rec1#rec.field,

    %% inside a binary
    <<"bin">> = <<(DS->bin)/binary>>,
    <<1, 1>> = <<1, (DS->a)/integer>>,

    %% inside a begin ... end block
    1 = begin DS->a end,

    %% as the last expression of a fun body
    Fun0 = fun() -> DS->a end,
    1 = Fun0(),

    %% with the fun argument used as the key
    Fun1 = fun(Key) -> DS->Key end,
    2 = Fun1(b),

    %% inside a named fun with more than one clause
    Fun2 = fun Loop(0) -> DS->a; Loop(N) -> Loop(N - 1) end,
    1 = Fun2(3),

    %% inside a fun handed to a higher order function
    [1, 2] = lists:map(fun(Key) -> DS->Key end, [a,b]),

    %% inside list comprehensions: body, filter, and generator source
    [1, 1, 1] = [DS->a || _ <- [1,2,3]],
    [1, 2] = [V || V <- [1,2], DS->a =:= 1],
    [1, 2, 3] = [V || V <- DS->nums],

    %% inside a binary comprehension
    <<1, 2>> = << <<V>> || V <- [DS->a, 2] >>,

    %% a nested map comes back whole, then gets looked into with a variable
    Nested = DS->nested,
    5 = Nested->inner,

    %% a fun stored under a key
    Fun3 = DS->fun_val,
    fun_value = Fun3(),

    %% on the right hand side of a match
    X = DS->a,
    X = 1,

    %% as an operand: the capture stops at the operator
    2 = DS->a + 1,
    0 = DS->a - 1,
    true = DS->a =:= 1,

    ok.

%%====================================================================
%% Clause heads, guards, and nesting. The point of most of these is that
%% a `Var ->` that ends a clause head is *not* turned into a lookup.
%%====================================================================
control_flow_tests() ->
    ?PRINT_FUN,
    DS = ds_data(),

    %% a case whose clause pattern ends in a variable, followed by a lookup
    1 = case x of
            a -> nope;
            _V -> DS->a
        end,

    %% clause guards are left alone, and a lookup in the body still works
    1 = case 5 of
            G when G > 0 -> DS->a;
            _ -> nope
        end,

    %% if with comma-separated guards and multiple clauses
    N = 5,
    1 = if
            N > 10 -> nope;
            N > 0, N < 10 -> DS->a
        end,

    %% receive: several clauses, a guard, and an after clause
    self() ! {tag, 1},
    1 = receive
            {other, _} -> nope;
            {tag, RV} when RV > 0 -> DS->a
        after 0 -> timeout
        end,

    %% receive: falling through to after
    1 = receive
            never_sent -> nope
        after 0 -> DS->a
        end,

    %% a lookup in the after body combined with one in the body
    self() ! nothing,
    1 = receive
            nothing -> DS->a
        after 0 -> DS->b
        end,

    %% nested case inside case
    1 = case 1 of
            1 -> case 2 of
                     2 -> DS->a
                 end
        end,

    %% a fun inside a case clause body
    1 = case 1 of
            _ -> (fun() -> DS->a end)()
        end,

    %% the try form that is supported: no `of`, one catch clause
    1 = try 1 catch _:_ -> nope end,
    1 = try erlang:error(boom) catch _:_ -> DS->a end,

    %% lookups after a try expression has ended
    2 = (try 1 catch _:_ -> 0 end) + DS->a,

    true = case DS->t_bool of
        true -> true;
        false -> false
    end,

    ok.

%%====================================================================
%% Macros. epp expands macro bodies before the transform runs, so the
%% bracket that selects get_list/2 is the one at the *call* site.
%%====================================================================
macro_tests() ->
    ?PRINT_FUN,
    DS = ds_data(),

    1 = ?GET(DS, a),
    [1, 2] = ?GET(DS, [a,b]),

    %% in a nested position
    Fun = fun() -> ?GET(DS, a) end,
    1 = Fun(),

    %% twice in the same term
    [1, 2] = [?GET(DS, a), ?GET(DS, b)],

    %% inside a case clause body
    1 = case 1 of
            _ -> ?GET(DS, a)
        end,
    ok.

macro_body_tests() ->
    ?PRINT_FUN,
    DS = ds_data(),

    %1 = ?MACRO_BODY(DS->a),
    %[1] = ?MACRO_BODY(DS->[a]),
    %1 = ?MACRO_BODY(?MACRO_BODY2(DS->a)),
    true = ?MACRO_BODY(DS->t_bool),
    false = not(?MACRO_BODY(DS->t_bool)),
    false = ?MACRO_BODY(not(DS->t_bool)),
    true = ?IF_TRUE(DS->t_bool, true),
    true = ?IF_TRUE(not(DS->f_bool), true),
    ok.

%%====================================================================
%% Direct tests of the exported helper functions. These bypass the parser
%% hijack, so they can also cover token sequences that are not valid
%% Erlang source (such as a non-variable on the left of ->).
%%====================================================================
token_tests() ->
    ?PRINT_FUN,
    %% Obj->Key becomes ds:get(Obj, Key)
    arrow_equiv("Obj->key.", "ds:get(Obj, key)."),

    %% the key may be a string, tuple, or parenthesized expression
    arrow_equiv("Obj->\"k\".", "ds:get(Obj, \"k\")."),
    arrow_equiv("Obj->{a}.", "ds:get(Obj, {a})."),
    arrow_equiv("Obj->(K).", "ds:get(Obj, (K))."),

    %% a bracket right after the arrow selects get_list/2
    arrow_equiv("Obj->[a,b].", "ds:get_list(Obj, [a, b])."),

    %% a lookup nested in another expression
    arrow_equiv("f(Obj->key).", "f(ds:get(Obj, key))."),

    %% a non-variable on the left of -> is left completely alone. This is not
    %% valid Erlang source, so the tokens have to be built by hand.
    NotAVar = [{atom,1,not_a_var}, {'->',1}, {atom,1,key}],
    NotAVar = ds_syntax:arrow(NotAVar),

    %% clause heads: a trailing variable before -> is not a lookup
    unchanged("case X of Pattern -> ok end."),
    unchanged("case X of a -> ok; Pattern -> ok end."),
    unchanged("receive Pattern -> ok end."),
    unchanged("receive Pattern -> ok after 0 -> timeout end."),
    unchanged("fun(Pattern) -> ok end."),
    unchanged("if Guard -> ok end."),
    unchanged("try a catch _:_ -> ok end."),

    %% ...but a real lookup in a clause *body* is still converted
    arrow_equiv("case X of Pattern -> Obj->key end.",
                "case X of Pattern -> ds:get(Obj, key) end."),

    %% bracket/1 converts Obj[Key] (not currently wired into the arrow pass)
    bracket_equiv("Obj[key].", "ds:get(Obj, key)."),
    NotABracket = [{atom,1,a}, {atom,1,b}],
    NotABracket = ds_syntax:bracket(NotABracket),

    ok.

%% The transform output, parsed, must equal the AST of the expected source.
%% Both sides go through erl_scan/erl_parse by hand, so the (hijacked) parser
%% used to compile this module is not involved.
arrow_equiv(Source, ExpectedSource) ->
    equiv(fun ds_syntax:arrow/1, Source, ExpectedSource).

bracket_equiv(Source, ExpectedSource) ->
    equiv(fun ds_syntax:bracket/1, Source, ExpectedSource).

equiv(Fun, Source, ExpectedSource) ->
    Expected = parse_exprs(scan(ExpectedSource)),
    Expected = parse_exprs(Fun(scan(Source))),
    ok.

unchanged(Source) ->
    Tokens = scan(Source),
    Tokens = ds_syntax:arrow(Tokens),
    ok.

%% Deliberately does not go through the (hijacked) parser
parse_exprs(Tokens) ->
    {ok, Exprs} = erl_parse:parse_exprs(Tokens),
    Exprs.

scan(Source) ->
    {ok, Tokens, _} = erl_scan:string(Source),
    Tokens.

%% Small helpers used above
id(X) -> X.

add(A, B) -> A + B.

to_atom(X) ->
    list_to_atom(X).

call_that_returns_d() ->
    d.

%%====================================================================
%% Known gaps (found while writing these tests, deliberately not tested
%% here because the compiler rejects or crashes on them):
%%
%%   - try expressions are only supported in the `try Expr catch _:_ -> Body`
%%     shape. `try ... of`, multiple `of`/`catch` clauses, and any `->`
%%     between `try` and its catch pattern fail to compile.
%%   - a key that starts with a unary operator, a binary (<<>>), a char
%%     literal ($a), or a `#` (map/record literal) crashes the transform
%%     with a function_clause in capture_rest_of_expr/3.
%%   - a parenthesized/bracketed/curly key followed directly by a closing
%%     delimiter or an operator (e.g. `f(Obj->(K))`, `[Obj->[a]]`,
%%     `Obj->[a] ++ [b]`) crashes in the same place.
%%====================================================================
