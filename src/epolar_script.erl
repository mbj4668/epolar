-module(epolar_script).

-export([main/1]).

-include_lib("epolar/include/epolar.hrl").

main(Args) ->
    io:setopts([{encoding, unicode}]),
    eclip:parse(Args, spec(), #{}).

spec() ->
    #{
        require_cmd => true,
        cmds =>
            [
                cmd_convert(),
                cmd_print()
            ]
    }.

cmd_convert() ->
    #{
        cmd => "convert",
        help =>
            "Convert a polar file between formats.\n\n"
            "Supported input formats: orc (ORC SYLK .slk), csv.\n"
            "Supported output formats: csv, predictwind, sailgrib.\n\n"
            "If --from or --to is not given, the format is detected "
            "from the file extension (.slk, .csv, .pol, .txt).",
        opts => [
            #{
                long => "from",
                type => {enum, in_formats()},
                help => "Input format."
            },
            #{
                long => "to",
                type => {enum, out_formats()},
                help => "Output format."
            },
            #{
                long => "sail",
                type => string,
                default => "BestPerf",
                help =>
                    "Sail configuration to select when reading ORC format "
                    "(default: BestPerf)."
            }
        ],
        args => [
            #{name => infile, metavar => "INFILE", type => file},
            #{name => outfile, metavar => "OUTFILE", type => string}
        ],
        cb => fun convert/7
    }.

in_formats() ->
    [orc, csv].

out_formats() ->
    [csv, predictwind, sailgrib].

convert(_Env, _Stack, From, To, Sail, InFile, OutFile) ->
    FromFmt = detect_fmt(From, InFile, in_formats()),
    ToFmt = detect_fmt(To, OutFile, out_formats()),
    case read_polar(FromFmt, InFile, Sail) of
        {ok, Polar} ->
            write_polar(ToFmt, Polar, OutFile);
        {error, Reason} ->
            die("~s: ~p\n", [InFile, Reason])
    end.

detect_fmt(undefined, FName, Allowed) ->
    Ext = string:lowercase(filename:extension(FName)),
    Fmt =
        case Ext of
            ".slk" -> orc;
            ".csv" -> csv;
            ".pol" -> predictwind;
            ".txt" -> sailgrib;
            _ -> die("Cannot detect format from extension '~s'\n", [Ext])
        end,
    case lists:member(Fmt, Allowed) of
        true ->
            Fmt;
        false ->
            die(
                "Format '~s' (detected from extension) is not valid here\n",
                [Fmt]
            )
    end;
detect_fmt(Fmt, _FName, _Allowed) ->
    Fmt.

read_polar(orc, InFile, Sail) ->
    case epolar_orc:read_sylk(InFile) of
        {ok, Map} ->
            SailBin = list_to_binary(Sail),
            case maps:find(SailBin, Map) of
                {ok, Polar} ->
                    {ok, Polar};
                error ->
                    Sails = [binary_to_list(S) || S <- maps:keys(Map)],
                    die("Sail '~s' not found. Available: ~s\n", [
                        Sail, lists:join(", ", Sails)
                    ])
            end;
        Error ->
            Error
    end;
read_polar(csv, InFile, _Sail) ->
    epolar_csv:read_file(InFile).

write_polar(csv, Polar, OutFile) ->
    epolar_csv:write_file(Polar, OutFile);
write_polar(predictwind, Polar, OutFile) ->
    epolar_predictwind:write_file(Polar, OutFile);
write_polar(sailgrib, Polar, OutFile) ->
    epolar_sailgrib:write_file(Polar, OutFile).

die(Fmt, Args) ->
    io:format(standard_error, Fmt, Args),
    halt(1).

cmd_print() ->
    #{
        cmd => "print",
        args => [#{name => infname, metavar => "INFILE", type => file}],
        cb => fun print/3
    }.

print(_, _, FName) ->
    {ok, Sylk} = epolar_orc:read_sylk(FName),
    lists:foreach(
        fun({Cond, Polar}) ->
            io:format("~s\n", [Cond]),
            io:format("~*..=s\n", [byte_size(Cond), ""]),
            io:nl(),
            print_polar(Polar),
            io:nl()
        end,
        maps:to_list(Sylk)
    ).

print_polar(Polar) ->
    lists:foldl(
        fun(PTab, {TWS, First}) ->
            First orelse io:nl(),
            print_ptable(TWS, PTab),
            {TWS + 2, false}
        end,
        {6, true},
        tuple_to_list(Polar)
    ).

print_ptable(TWS, PTable) ->
    io:format("TWS: ~p kt\n\n", [TWS]),
    Data =
        [
            {"TWA", "BSP", "VMG", "AWS", "AWA", "Heel"}
            | [
                {fd(TWA), fk(BSP), fk(VMG), fk1(AWS), fd(AWA), fd(Heel)}
             || {TWA, _, #prow{bsp = BSP, vmg = VMG, aws = AWS, awa = AWA, heel = Heel}} <-
                    PTable
            ]
        ],
    io:put_chars(mtab:format(Data, #{style => simple, indent => "  "})).

fd(Deg) ->
    fx(Deg, 10, "°").

fk(Knots) ->
    fx(Knots, 100, "").

fk1(Knots) ->
    fx(Knots, 100, 1, "").

fx(V, Res, Unit) ->
    fx(V, Res, round(math:log10(Res)), Unit).

fx(V, Res, Dec, Unit) ->
    case (V div Res) * Res of
        V ->
            %% No decimals
            io_lib:format("~w~s", [V div Res, Unit]);
        _ ->
            io_lib:format("~.*f~s", [Dec, V / Res, Unit])
    end.
