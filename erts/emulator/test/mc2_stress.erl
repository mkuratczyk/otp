-module(mc2_stress).

%% erl -noshell -run mc2_stress main Mode Workload N Ops Window [LivePct GroupWords WorkFactor MinWork GrowPct MaxWork]
%% Mode: stock | layout | mc2; Workload: fifo | map | mixed. Compare the digest with a stock run.
-export([main/1, run/4]).

main([Mode, Workload, N, Ops, Window | Conf]) ->
    erts_debug:set_internal_state(available_internal_state, true),
    case Conf of
        [] -> ok;
        _ -> true = erts_debug:set_internal_state(mc2_config,
                         list_to_tuple([list_to_integer(C) || C <- Conf]))
    end,
    R = run(list_to_atom(Mode), list_to_atom(Workload), list_to_integer(N),
            {list_to_integer(Ops), list_to_integer(Window)}),
    io:format("~p~n", [R]),
    halt().

run(Mode, Workload, N, {Ops, Window}) ->
    Parent = self(),
    {Pid, Ref} = spawn_monitor(fun() ->
        case Mode of
            stock -> ok;
            _ ->
                true = erts_debug:set_internal_state(mc2_window_words, Window),
                true = erts_debug:set_internal_state(mc2_collect_windows, Mode =/= layout)
        end,
        T0 = erlang:monotonic_time(millisecond),
        Digest = work(Workload, N, Ops),
        T1 = erlang:monotonic_time(millisecond),
        Stats = case Mode of
                    stock -> [];
                    _ -> erts_debug:get_internal_state(mc2_stats)
                end,
        Parent ! {self(), Digest, T1 - T0, Stats}
    end),
    receive
        {Pid, Digest, Ms, Stats} ->
            erlang:demonitor(Ref, [flush]),
            Keep = [cycles, aborted, resets, released_windows, evacuated_windows,
                    copied_words, remset_slots, groups, dead_offheap,
                    fallback_majors, max_slice_ns, max_evac_ns, max_finish_ns,
                    old_used, address_words],
            #{digest => Digest, ms => Ms,
              stats => maps:with(Keep, maps:from_list(Stats))};
        {'DOWN', Ref, process, Pid, Reason} ->
            {crashed, Reason}
    end.

item(I) ->
    Bin = <<I:64, (binary:copy(<<(I band 255):8>>, 200))/binary>>,
    Sub = binary:part(Bin, 3, 20),
    Extra = case I rem 97 of
                0 -> atomics:new(1, []);
                1 -> lists:seq(1, 300);
                2 -> maps:from_list([{K, K * I} || K <- lists:seq(1, 40)]);
                _ -> I
            end,
    {I, integer_to_list(I), Bin, Sub, #{a => I, b => [I, I + 1]},
     fun() -> I end, float(I), I * 1000000000000000000000, Extra}.

check(I, {I, L, Bin, Sub, M, F, Fl, Big, Extra} = Item) ->
    {I, L, Bin, Sub, M, _, Fl, Big, Extra0} = item(I),
    I = F(),
    case Extra of
        Ref when is_reference(Ref) -> ok;
        _ -> Extra = Extra0
    end,
    Item;
check(I, Other) ->
    error({corrupt, I, Other}).

work(fifo, N, Ops) ->
    Q = queue:from_list([item(I) || I <- lists:seq(1, N)]),
    fifo(N + 1, N + Ops, Q, 1);
work(map, N, Ops) ->
    M = maps:from_list([{I, item(I)} || I <- lists:seq(1, N)]),
    map(0, Ops, N, M);
work(mixed, N, Ops) ->
    Q = queue:from_list([item(I) || I <- lists:seq(1, N)]),
    M = maps:from_list([{I, item(I)} || I <- lists:seq(1, N div 2)]),
    mixed(N + 1, N + Ops, N, Q, 1, M).

fifo(I, End, Q, _Next) when I > End ->
    erlang:phash2(norm(queue:to_list(Q)));
fifo(I, End, Q0, Next) ->
    {{value, Item}, Q1} = queue:out(Q0),
    check(Next, Item),
    fifo(I + 1, End, queue:in(item(I), Q1), Next + 1).

map(I, Ops, _N, M) when I >= Ops ->
    maps:foreach(fun(K, V) -> check(element(1, V), V), true = is_integer(K) end, M),
    erlang:phash2(norm(lists:sort(maps:to_list(M))));
map(I, Ops, N, M) ->
    K = (I * 7919) rem N + 1,
    map(I + 1, Ops, N, M#{K := item(I + N)}).

mixed(I, End, _N, Q, _Next, M) when I > End ->
    maps:foreach(fun(_K, V) -> check(element(1, V), V) end, M),
    erlang:phash2(norm({queue:to_list(Q), lists:sort(maps:to_list(M))}));
mixed(I, End, N, Q0, Next, M) ->
    {{value, Item}, Q1} = queue:out(Q0),
    check(Next, Item),
    K = (I * 7919) rem (N div 2) + 1,
    mixed(I + 1, End, N, queue:in(item(I), Q1), Next + 1, M#{K := item(I)}).

norm(R) when is_reference(R) -> ref;
norm(L) when is_list(L) -> [norm(E) || E <- L];
norm(T) when is_tuple(T) -> list_to_tuple(norm(tuple_to_list(T)));
norm(M) when is_map(M) -> maps:map(fun(_, V) -> norm(V) end, M);
norm(X) -> X.
