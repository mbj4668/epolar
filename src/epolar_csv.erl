-module(epolar_csv).

%%% Read and write polar files in CSV format, as used by e.g. Seapilot.
%%%
%%% Format (semicolon or comma separated):
%%%   twa/tws;6;8;10;12;14;16;18;20
%%%   40;4.72;5.53;6.18;6.50;6.60;6.63;6.64;6.64
%%%   ...
%%%
%%% Only BSP is stored in this format; vmg and other fields are left
%%% as 'undefined' in read polars.  Beat/run optimal TWA is computed
%%% from the BSP values on read.

-export([read_file/1, write_file/2]).

-include_lib("epolar/include/epolar.hrl").

-define(TWS_LIST, [6, 8, 10, 12, 14, 16, 18, 20]).
-define(TWA_LIST, [40, 45, 52, 60, 70, 75, 80, 90, 110, 120, 135, 150, 165, 180]).

-spec read_file(string()) -> {ok, epolar:polar()} | {error, term()}.
read_file(FName) ->
    case file:read_file(FName) of
        {ok, Data} ->
            try
                parse(split_lines(Data))
            catch
                throw:Err -> Err
            end;
        Err ->
            Err
    end.

-spec write_file(epolar:polar(), string()) -> ok | {error, term()}.
write_file(Polar, FName) ->
    case file:open(FName, [write]) of
        {ok, Fd} ->
            try
                do_write(Fd, Polar)
            after
                file:close(Fd)
            end;
        Err ->
            Err
    end.

split_lines(Data) ->
    Lines =
        case binary:split(Data, <<"\r\n">>, [global, trim_all]) of
            [_] -> binary:split(Data, <<"\n">>, [global, trim_all]);
            L -> L
        end,
    [split_sep(L) || L <- Lines].

split_sep(Line) ->
    case binary:split(Line, <<";">>, [global]) of
        [_] -> binary:split(Line, <<",">>, [global]);
        Fields -> Fields
    end.

parse([[Header | TWS_Strs] | Rows]) ->
    case is_header(Header) of
        true ->
            TWSList = [round(to_float(T)) || T <- TWS_Strs],
            Polar0 = list_to_tuple(lists:duplicate(8, [])),
            Polar1 = lists:foldl(
                fun(Row, P) -> parse_row(Row, TWSList, P) end,
                Polar0,
                Rows
            ),
            Polar2 = list_to_tuple(
                [mark_optimal(element(I, Polar1)) || I <- lists:seq(1, 8)]
            ),
            {ok, Polar2};
        false ->
            throw({error, unknown_header})
    end;
parse(_) ->
    throw({error, empty_file}).

is_header(<<C, _/binary>>) when C >= $A, C =< $Z -> true;
is_header(<<C, _/binary>>) when C >= $a, C =< $z -> true;
is_header(_) -> false.

parse_row([TWA_Str | BSP_Strs], TWSList, Polar) ->
    TWA = round(to_float(TWA_Str) * 10),
    lists:foldl(
        fun({TWS, BSP_Str}, Acc) ->
            BSP = round(to_float(BSP_Str) * 100),
            Idx = tws_to_idx(TWS),
            PTab0 = element(Idx, Acc),
            PRow = #prow{bsp = BSP},
            PTab1 = lists:keymerge(1, [{TWA, undefined, PRow}], PTab0),
            setelement(Idx, Acc, PTab1)
        end,
        Polar,
        lists:zip(TWSList, BSP_Strs)
    ).

tws_to_idx(6) -> 1;
tws_to_idx(8) -> 2;
tws_to_idx(10) -> 3;
tws_to_idx(12) -> 4;
tws_to_idx(14) -> 5;
tws_to_idx(16) -> 6;
tws_to_idx(18) -> 7;
tws_to_idx(20) -> 8;
tws_to_idx(T) -> throw({error, {unknown_tws, T}}).

to_float(Bin) ->
    try
        binary_to_float(Bin)
    catch
        _:_ ->
            try
                float(binary_to_integer(Bin))
            catch
                _:_ ->
                    throw({error, {bad_number, Bin}})
            end
    end.

%% Mark the beat- and run-optimal TWA entries based on VMG.
mark_optimal([]) ->
    [];
mark_optimal(PTab) ->
    BeatTWA = best_twa(PTab, fun vmg_beat/1),
    RunTWA = best_twa(PTab, fun vmg_run/1),
    [
        {TWA,
            if
                TWA =:= BeatTWA -> beat;
                TWA =:= RunTWA -> run;
                true -> undefined
            end,
            PRow}
        || {TWA, _, PRow} <- PTab
    ].

best_twa(PTab, VMGFun) ->
    {_, BestTWA} = lists:max([{VMGFun(E), TWA} || {TWA, _, _} = E <- PTab]),
    BestTWA.

vmg_beat({TWA, _, #prow{bsp = BSP}}) ->
    BSP * math:cos(TWA / 10 * math:pi() / 180).

vmg_run({TWA, _, #prow{bsp = BSP}}) ->
    -BSP * math:cos(TWA / 10 * math:pi() / 180).

do_write(Fd, Polar) ->
    io:format(Fd, "twa/tws", []),
    lists:foreach(fun(TWS) -> io:format(Fd, ";~w", [TWS]) end, ?TWS_LIST),
    io:nl(Fd),
    lists:foreach(
        fun(TWA) ->
            io:format(Fd, "~w", [TWA]),
            lists:foreach(
                fun(TWS) ->
                    {_, PRow} = epolar:get_from_true_wind(TWS * 100, TWA * 10, Polar),
                    io:format(Fd, ";~.2f", [PRow#prow.bsp / 100])
                end,
                ?TWS_LIST
            ),
            io:nl(Fd)
        end,
        ?TWA_LIST
    ).
