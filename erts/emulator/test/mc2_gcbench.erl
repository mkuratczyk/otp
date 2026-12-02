-module(mc2_gcbench).
-export([main/1]).

%% erl -noshell -run mc2_gcbench main Mode Workload Seconds [Window LivePct GroupWords WorkFactor MinWork GrowPct [MaxWork [FragPct]]]
%% Mode: stock | layout | mc2
%% Workloads:
%%   stable  - 300k-entry map, hot 1% updated at 4096/s, temp garbage per update
%%   churn   - 300k-entry map, all entries replaced, saturation
%%   skewed  - 300k-entry map, random keys, 90% of updates to 10% of keys, saturation
%%   tree    - 200k-entry gb_tree, random keys replaced, saturation
%%   fifo    - 64k-message queue (256 B refc binaries), in/out at saturation
%%   drain   - repeatedly fill a 262144-message queue, then drain it
main([Mode0, Workload0, Secs0 | Conf]) ->
    erts_debug:set_internal_state(available_internal_state, true),
    Mode = list_to_atom(Mode0),
    Workload = list_to_atom(Workload0),
    Secs = list_to_integer(Secs0),
    {Window, Tune} = case Conf of
                         [] -> {32768, []};
                         [W | T] -> {list_to_integer(W), [list_to_integer(X) || X <- T]}
                     end,
    case Tune of
        [] -> ok;
        _ -> true = erts_debug:set_internal_state(mc2_config, list_to_tuple(Tune))
    end,
    Parent = self(),
    Worker = spawn_opt(fun() ->
        case Mode of
            stock -> ok;
            _ ->
                true = erts_debug:set_internal_state(mc2_window_words, Window),
                true = erts_debug:set_internal_state(mc2_collect_windows, Mode =/= layout)
        end,
        State0 = setup(Workload),
        Warm = erlang:monotonic_time(microsecond) + 3000000,
        {Ops0, State} = loop(Workload, State0, Warm, 0),
        Parent ! {ready, self()},
        receive go -> ok end,
        End = erlang:monotonic_time(microsecond) + Secs * 1000000,
        {Ops1, Final} = loop(Workload, State, End, Ops0),
        Ops = Ops1 - Ops0,
        Stats = case Mode of
                    stock -> #{};
                    _ -> maps:from_list(erts_debug:get_internal_state(mc2_stats))
                end,
        Parent ! {done, Ops, erlang:phash2(Final) band 0, Stats},
        receive stop -> ok end
    end, [{message_queue_data, off_heap}]),
    receive {ready, Worker} -> ok end,
    Tracer = spawn(fun() -> tracer(#{}, []) end),
    erlang:trace(Worker, true, [garbage_collection, monotonic_timestamp, {tracer, Tracer}]),
    Mem = spawn(fun() -> mem_sampler(Worker, {0, 0, 0}) end),
    T0 = erlang:monotonic_time(microsecond),
    Worker ! go,
    {Ops, Stats} = receive {done, O, _, S} -> {O, S} end,
    T1 = erlang:monotonic_time(microsecond),
    erlang:trace(Worker, false, [garbage_collection]),
    Worker ! stop,
    Tracer ! {stop, self()},
    Pauses = receive {pauses, P} -> P end,
    Mem ! {stop, self()},
    {PeakWords, YoungSum, Samples} = receive {peak, PW} -> PW end,
    report(Mode, Workload, Ops, T1 - T0, Pauses, PeakWords, YoungSum div max(1, Samples), Stats),
    halt().

tracer(Start, Acc) ->
    receive
        {trace_ts, _, Ev, _Info, Ts} when Ev =:= gc_minor_start; Ev =:= gc_major_start ->
            tracer(Start#{kind => Ev, t => Ts}, Acc);
        {trace_ts, _, Ev, _Info, Ts} when Ev =:= gc_minor_end; Ev =:= gc_major_end ->
            case Start of
                #{t := T0, kind := K} ->
                    Kind = case K of gc_major_start -> major; _ -> minor end,
                    tracer(#{}, [{Kind, erlang:convert_time_unit(Ts - T0, native, nanosecond)} | Acc]);
                _ -> tracer(#{}, Acc)
            end;
        {stop, From} ->
            flush_trace(),
            From ! {pauses, Acc};
        _ -> tracer(Start, Acc)
    end.

flush_trace() -> receive {trace_ts, _, _, _, _} -> flush_trace() after 100 -> ok end.

mem_sampler(Pid, {Peak, YoungSum, N} = Acc) ->
    receive {stop, From} -> From ! {peak, Acc}
    after 20 ->
        case erlang:process_info(Pid, [total_heap_size, heap_size]) of
            [{total_heap_size, W}, {heap_size, Y}] ->
                mem_sampler(Pid, {max(Peak, W), YoungSum + Y, N + 1});
            undefined -> mem_sampler(Pid, Acc)
        end
    end.

report(Mode, Workload, Ops, Us, Pauses, PeakWords, AvgYoung, Stats) ->
    All = lists:sort([D || {_, D} <- Pauses]),
    Majors = [D || {major, D} <- Pauses],
    N = length(All),
    Pct = fun(Q) when N > 0 -> lists:nth(max(1, min(N, round(Q * N))), All) / 1.0e6;
             (_) -> 0.0 end,
    Total = lists:sum(All) / 1.0e6,
    io:format("~s ~s ops/s=~w gcs=~p majors=~p gc_ms=~.1f "
              "p50=~.3f p99=~.3f p999=~.3f max=~.3f peak_mb=~.1f young_mb=~.1f~n",
              [Mode, Workload, round(Ops / (Us / 1.0e6)), N, length(Majors), Total,
               Pct(0.5), Pct(0.99), Pct(0.999), Pct(1.0),
               PeakWords * 8 / 1048576, AvgYoung * 8 / 1048576]),
    case maps:size(Stats) of
        0 -> ok;
        _ ->
            Keys = [cycles, aborted, fallback_majors, released_windows, evacuated_windows,
                    copied_words, groups, remset_slots, dead_offheap, max_slice_ns,
                    max_snapshot_ns, max_finish_ns, max_evac_ns, slice_ns, slices,
                    snapshot_words, marked_words, swept_words, mark_ns, sweep_ns, evac_ns,
                    evac_batches, evac_young_words, evac_s2_words,
                    sweep_s2_words, sweep_s2_ns, offheap_ns],
            io:format("  ~p~n", [[{K, maps:get(K, Stats)} || K <- Keys]])
    end.

-define(N, 300000).
-define(T, 200000).

setup(stable) -> maps:from_list([{I, value(I)} || I <- lists:seq(1, ?N)]);
setup(churn) -> maps:from_list([{I, value(I)} || I <- lists:seq(1, ?N)]);
setup(skewed) -> maps:from_list([{I, value(I)} || I <- lists:seq(1, ?N)]);
setup(tree) -> gb_trees:from_orddict([{I, value(I)} || I <- lists:seq(1, ?T)]);
setup(fifo) -> queue:from_list([msg(I) || I <- lists:seq(1, 65536)]);
setup(drain) -> {queue:new(), 0}.

value(I) -> {I, [I, I + 1, I + 2], <<I:64>>}.

msg(I) ->
    {msg, I, erlang:make_ref(), #{seq => I, exchange => <<"amq.direct">>},
     binary:copy(<<(I band 255)>>, 256)}.

loop(W, S, End, Ops) ->
    case Ops band 1023 of
        0 ->
            case erlang:monotonic_time(microsecond) >= End of
                true -> {Ops, S};
                false -> loop(W, step(W, S, Ops), End, Ops + 1)
            end;
        _ -> loop(W, step(W, S, Ops), End, Ops + 1)
    end.

step(stable, Map, I) ->
    case I band 15 of
        0 -> pace(I);
        _ -> ok
    end,
    Sum = lists:sum(lists:seq(1, 1024 + (I rem 16))),
    Map#{(I rem (?N div 100)) + 1 := value(Sum + I)};
step(churn, Map, I) ->
    Map#{(I rem ?N) + 1 := value(I)};
step(skewed, Map, I) ->
    R = scramble(I),
    K = case I rem 10 of
            0 -> R rem ?N;
            _ -> R rem (?N div 10)
        end,
    Map#{K + 1 := value(I)};
step(tree, T, I) ->
    gb_trees:update(scramble(I) rem ?T + 1, value(I), T);
step(fifo, Q0, I) ->
    {{value, _}, Q1} = queue:out(Q0),
    queue:in(msg(I), Q1);
step(drain, {Q, Len}, I) when Len >= 0 ->
    case Len of
        262144 -> {Q, -Len};
        _ -> {queue:in(msg(I), Q), Len + 1}
    end;
step(drain, {Q0, NegLen}, _I) ->
    {{value, _}, Q1} = queue:out(Q0),
    case NegLen + 1 of
        0 -> {Q1, 0};
        L -> {Q1, L}
    end.

scramble(I) -> (I * 2654435761) band 16#7FFFFFFF.

%% 4096 updates/s offered: sleep when ahead of schedule.
pace(I) ->
    Due = case get(start) of
              undefined -> put(start, erlang:monotonic_time(microsecond)), 0;
              S -> S + I * 1000000 div 4096 - erlang:monotonic_time(microsecond)
          end,
    case Due > 1000 of
        true -> receive after Due div 1000 -> ok end;
        false -> ok
    end.
