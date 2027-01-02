#!/usr/bin/env swipl
/** zara-expert: the single invocation interface for expert systems.

Every invocation goes through this one entry point; no per-expert bespoke
commands. Subcommands:

    zara-expert help                     Show this usage (also --help / -h).
    zara-expert packs                    List pack names, one per line.
    zara-expert list                     List packs with capabilities and summaries.
    zara-expert facts PACK               Run PACK/probes.sh and emit K=V facts.
    zara-expert diagnose [PACK] K=V...   Observe facts (default pack: quasar-ui;
                                         runs PACK/probes.sh when no facts given),
                                         print hypothesis/probe/verification.
    zara-expert query PACK GOAL          Run a Prolog goal in PACK's expert module.
    zara-expert repl [PACK]              Interactive terminal REPL (TUI-style
                                         prompt; commands: help, list, use,
                                         observe, facts, probes, diagnose,
                                         reset, query, test, clear, quit).
    zara-expert test [PACK|all]          Run model-free tests (default: all packs).
    zara-expert coverage --checkout DIR  Audit: journey specs on disk vs the surface registry.
    zara-expert health --ledger DIR --commits C1,C2,...   Per-commit suite health from the run ledger.
    zara-expert define NAME KIND         Scaffold a new expert pack under ./.zara/experts/NAME/.
    zara-expert confirm --ledger DIR HYP  Record that a hypothesis was confirmed by acting evidence.
    zara-expert refute  --ledger DIR HYP NOTE  Record a refutation with why; chain flags suspect.
    zara-expert chains  --ledger DIR     Per-chain confirmed/refuted record + suspect flags.
    zara-expert style-check [--project ID] [--generation N] [--obs-file FILE]

Conventions the interface enforces:
- Expert packs live in .zara/experts/<name>/{kb,tests}[/corpus|/bin].
- Tests are model-free and network-free; `test` is the merge gate and
  its exit code propagates.
- New knowledge lands as facts/rules in the right pack; when no pack
  fits, `define` scaffolds one rather than letting knowledge scatter.
*/
:- use_module(library(lists)).
:- use_module(library(apply)).
:- use_module(library(readutil)).

%% Base dir (.zara/experts) resolved from this script's own location, so
%% every subcommand works regardless of the caller's cwd.
:- dynamic script_base/1.
:- prolog_load_context(file, File),
   file_directory_name(File, BinDir),
   file_directory_name(BinDir, Base),
   assertz(script_base(Base)).

:- dynamic repl_pack/1.
:- dynamic repl_module/1.
:- dynamic repl_color/0.

main :-
    current_prolog_flag(argv, Argv),
    strip_swipl_flags(Argv, Args),
    (   Args = [Command | Rest]
    ->  catch(dispatch(Command, Rest), Error, handle_error(Error))
    ;   usage, halt(2)
    ).

strip_swipl_flags([X|T], Rest) :-
    atom(X),
    sub_atom(X, 0, 1, _, '-'),
    X \= '--help',
    X \= '-h',
    !,
    strip_swipl_flags(T, Rest).
strip_swipl_flags(T, T).

handle_error(Error) :-
    (   nonvar(Error), Error = unwind(halt(Status))
    ->  halt(Status)
    ;   nonvar(Error), Error = unwind(abort)
    ->  halt(1)
    ;   nonvar(Error), Error = zara_expert_error(Message)
    ->  print_error_message(Message),
        halt(2)
    ;   catch(message_to_string(Error, Message), _, fail)
    ->  print_error_message(Message),
        halt(2)
    ;   format(user_error, "zara-expert: ~w~n", [Error]),
        halt(2)
    ).

print_error_message(Message) :-
    (   string(Message)
    ->  format(user_error, "zara-expert: ~s~n", [Message])
    ;   format(user_error, "zara-expert: ~w~n", [Message])
    ).

usage :-
    writeln("usage: zara-expert <command> [args]"),
    writeln("  help | --help | -h                   show this usage"),
    writeln("  packs                                list available expert packs"),
    writeln("  list                                 list packs with capabilities and summaries"),
    writeln("  facts PACK                           emit PACK/probes.sh K=V facts"),
    writeln("  diagnose [PACK] [K=V...]             observe facts and print hypothesis/probe/verification"),
    writeln("                                       (default pack: quasar-ui; auto-runs probes.sh)"),
    writeln("  query PACK GOAL                      run a Prolog goal against PACK's expert module"),
    writeln("  repl [PACK]                          interactive terminal REPL (TUI-style prompt)"),
    writeln("  test [PACK|all]                      run model-free pack tests (default: all packs)"),
    writeln("  coverage --checkout DIR              journey-spec coverage audit"),
    writeln("  health --ledger DIR --commits C1,C2  per-commit suite health from run ledger"),
    writeln("  define NAME KIND                     scaffold a new pack under ./.zara/experts/NAME/"),
    writeln("  confirm/refute --ledger DIR HYP [--note NOTE] | chains --ledger DIR"),
    writeln("  style-check [--project ID] [--generation N] [--obs-file FILE]").

dispatch(help, _) :- !, usage, halt(0).
dispatch('--help', _) :- !, usage, halt(0).
dispatch('-h', _) :- !, usage, halt(0).

dispatch(packs, _) :- !,
    script_base(Base),
    discover_packs(Base, Packs),
    forall(member(Pack, Packs), writeln(Pack)),
    halt(0).

dispatch(list, _) :- !,
    script_base(Base),
    discover_packs(Base, Packs),
    forall(member(Pack, Packs), print_pack_line(Base, Pack)),
    halt(0).

dispatch(experts, Args) :- !,
    dispatch(list, Args).

dispatch(facts, [Pack|_]) :- !,
    script_base(Base),
    (   probe_command(Base, Pack, Cmd)
    ->  probe_facts(Cmd, Facts),
        forall(member(Fact, Facts), format("~s~n", [Fact])),
        halt(0)
    ;   format(atom(Message), "no probes.sh in pack '~w'", [Pack]),
        throw(zara_expert_error(Message))
    ).
dispatch(facts, _) :- !, usage, halt(2).

dispatch(test, Args) :- !,
    script_base(Base),
    parse_test_target(Args, Target),
    (   Target == all
    ->  discover_packs(Base, Packs),
        include(pack_has_tests(Base), Packs, TestPacks),
        run_all_tests(Base, TestPacks, Status),
        (   Status =:= 0
        ->  length(TestPacks, Count),
            format("tests: ~w pack(s) green~n", [Count]),
            halt(0)
        ;   halt(Status)
        )
    ;   Target = pack(Pack),
        run_test_pack(Base, Pack, Status),
        halt(Status)
    ).

dispatch(diagnose, Args0) :- !,
    script_base(Base),
    parse_diagnose_args(Args0, Pack, Facts),
    load_pack(Base, Pack, _ExpertFile, Module),
    require_pred(Module, observe, 2, Pack),
    require_pred(Module, hypothesis, 1, Pack),
    (   module_has(Module, reset_facts, 0)
    ->  catch(Module:reset_facts, _, true)
    ;   true
    ),
    resolve_diagnose_facts(Base, Pack, Facts, InputFacts),
    observe_facts(Module, InputFacts),
    findall(H, Module:hypothesis(H), Hypotheses0),
    sort(Hypotheses0, Hypotheses),
    (   Hypotheses == []
    ->  writeln("no hypothesis fires for the observed facts; add facts or author a new chain"),
        (   module_has(Module, reset_facts, 0)
        ->  catch(Module:reset_facts, _, true)
        ;   true
        ),
        halt(1)
    ;   forall(member(H, Hypotheses), print_hypothesis(Module, H)),
        (   module_has(Module, reset_facts, 0)
        ->  catch(Module:reset_facts, _, true)
        ;   true
        ),
        halt(0)
    ).

dispatch(query, Args) :- !, query_command(Args).
dispatch(invoke, Args) :- !, query_command(Args).

dispatch(repl, Args) :- !,
    script_base(Base),
    parse_repl_args(Args, MaybePack),
    retractall(repl_pack(_)),
    retractall(repl_module(_)),
    retractall(repl_color),
    (   color_enabled
    ->  assertz(repl_color)
    ;   true
    ),
    (   MaybePack == none
    ->  true
    ;   MaybePack = pack(StartPack),
        load_repl_pack(Base, StartPack)
    ),
    repl_banner,
    repl_loop(Base).

dispatch(coverage, Args) :- !,
    option_value(checkout, Args, Checkout),
    script_base(Base),
    format(atom(Expert), '~a/quasar-ui/kb/expert', [Base]),
    format(atom(Corpus), '~a/quasar-ui/corpus/build_corpus', [Base]),
    use_module(Expert),
    use_module(Corpus),
    findall(S, surface_spec(_, S), Mapped0), sort(Mapped0, Mapped),
    unmapped_specs(Checkout, Mapped, Unmapped),
    ( Unmapped == [] -> writeln("coverage: every tracked journey spec is mapped")
    ; writeln("UNMAPPED journey specs (register them in kb/expert.pl):"),
      forall(member(S, Unmapped), format("  ~w~n", [S])),
      halt(1)
    ).

dispatch(health, Args) :- !,
    option_value(ledger, Args, LedgerDir),
    option_value(commits, Args, Commits0),
    split_string(Commits0, ",", "", CommitStrings),
    maplist(atom_string, OrderedCommits, CommitStrings),
    script_base(Base),
    format(atom(LedgerMod), '~a/quasar-ui/kb/run_ledger', [Base]),
    use_module(LedgerMod),
    load_run_ledger(LedgerDir),
    forall(member(C, OrderedCommits),
           ( ( commit_health(C, H) -> format("~w: ~w~n", [C, H])
             ; format("~w: no recorded runs~n", [C]) )
           )),
    halt(0).

dispatch(confirm, Args) :- !,
    option_value(ledger, Args, LedgerDir),
    positional_args(Args, Positionals),
    ( Positionals = [Hyp] -> true ; usage, halt(2) ),
    ( option_value(note, Args, Note0) -> true ; Note0 = "" ),
    atom_string(Note, Note0),
    script_base(Base),
    format(atom(LedgerMod), '~a/quasar-ui/kb/run_ledger', [Base]),
    use_module(LedgerMod),
    record_consultation(LedgerDir, Hyp, confirmed, Note),
    chain_record(Hyp, Confirmed, Refuted),
    format("~w confirmed (record: ~w confirmed / ~w refuted)~n", [Hyp, Confirmed, Refuted]),
    halt(0).

dispatch(refute, Args) :- !,
    option_value(ledger, Args, LedgerDir),
    positional_args(Args, Positionals),
    ( Positionals = [Hyp] -> true ; usage, halt(2) ),
    ( option_value(note, Args, Note0), Note0 \= "" -> true
    ; writeln("refute requires --note \"why it was wrong (evidence)\""), halt(2) ),
    atom_string(Note, Note0),
    script_base(Base),
    format(atom(LedgerMod), '~a/quasar-ui/kb/run_ledger', [Base]),
    use_module(LedgerMod),
    record_consultation(LedgerDir, Hyp, refuted, Note),
    format("~w REFUTED - chain flagged suspect for future diagnose calls~n", [Hyp]),
    halt(0).

dispatch(chains, Args) :- !,
    option_value(ledger, Args, LedgerDir),
    script_base(Base),
    format(atom(LedgerMod), '~a/quasar-ui/kb/run_ledger', [Base]),
    use_module(LedgerMod),
    load_run_ledger(LedgerDir),
    ( chain_hypotheses(Hyps) ->
        forall(( member(H, Hyps),
                 chain_record(H, Confirmed, Refuted) ),
               ( ( suspect_chain(H) -> Sus = 'SUSPECT (latest: refuted)' ; Sus = '' ),
                 format("~w: ~w confirmed, ~w refuted ~w~n", [H, Confirmed, Refuted, Sus]) )),
        halt(0)
    ; writeln("no consultations recorded yet (confirm/refute build the record)"),
      halt(0)
    ).

dispatch('style-check', Args) :- !,
    script_base(Base),
    (   option_value(project, Args, Project0) -> atom_string(Project, Project0)
    ;   Project = 'workspace:zarathushtra'
    ),
    (   option_value(generation, Args, Gen0),
        atom_number(Gen0, Generation),
        integer(Generation)
    ->  true
    ;   Generation = 0
    ),
    (   option_value('obs-file', Args, File0) -> atom_string(ObsFile, File0)
    ;   ObsFile = user_input
    ),
    format(atom(Expert), '~a/style/kb/expert', [Base]),
    use_module(Expert),
    setup_call_cleanup(open_obs(ObsFile, In),
                       read_observations(In, Obs),
                       close_obs(ObsFile, In)),
    findall(Finding,
            ( member(O, Obs),
              style_findings(Project, Generation, O, Finding) ),
            Findings),
    report_style_findings(Findings).

dispatch(define, [Name, Kind]) :- !,
    scaffold(Name, Kind),
    format("scaffolded .zara/experts/~a/ - author kb/expert.pl rules and tests/expert-tests.pl pins, then add the pack to .zara/experts/README.md~n", [Name]),
    halt(0).
dispatch(_, _) :- usage, halt(2).

%% ---------------------------------------------------------------
%% Pack discovery and metadata

discover_packs(Base, Packs) :-
    directory_files(Base, Entries),
    findall(Name,
            ( member(Name, Entries),
              atom(Name),
              Name \= '.',
              Name \= '..',
              \+ sub_atom(Name, 0, 1, _, '.'),
              Name \= bin,
              pack_dir(Base, Name)
            ),
            Names),
    sort(Names, Packs).

pack_dir(Base, Name) :-
    format(atom(Dir), '~a/~a', [Base, Name]),
    exists_directory(Dir),
    (   format(atom(Kb), '~a/kb/expert.pl', [Dir]),
        exists_file(Kb)
    ;   format(atom(Tests), '~a/tests/expert-tests.pl', [Dir]),
        exists_file(Tests)
    ).

pack_has_kb(Base, Pack) :-
    format(atom(Kb), '~a/~a/kb/expert.pl', [Base, Pack]),
    exists_file(Kb).

pack_has_tests(Base, Pack) :-
    format(atom(Tests), '~a/~a/tests/expert-tests.pl', [Base, Pack]),
    exists_file(Tests).

pack_has_probes(Base, Pack) :-
    format(atom(Probes), '~a/~a/probes.sh', [Base, Pack]),
    exists_file(Probes).

pack_has_readme(Base, Pack) :-
    format(atom(Readme), '~a/~a/README.md', [Base, Pack]),
    exists_file(Readme).

print_pack_line(Base, Pack) :-
    findall(Flag,
            ( member(Flag, [kb, tests, probes, readme]),
              pack_feature(Base, Pack, Flag)
            ),
            Flags),
    pack_description(Base, Pack, Description),
    format("~w  ~w  ~w~n", [Pack, Flags, Description]).

pack_feature(Base, Pack, kb) :- pack_has_kb(Base, Pack).
pack_feature(Base, Pack, tests) :- pack_has_tests(Base, Pack).
pack_feature(Base, Pack, probes) :- pack_has_probes(Base, Pack).
pack_feature(Base, Pack, readme) :- pack_has_readme(Base, Pack).

pack_description(Base, Pack, Description) :-
    format(atom(Readme), '~a/~a/README.md', [Base, Pack]),
    (   exists_file(Readme)
    ->  setup_call_cleanup(open(Readme, read, In, [encoding(utf8)]),
                           read_first_nonempty_line(In, Line),
                           close(In)),
        (   Line == end_of_file
        ->  Description = '-'
        ;   trim_text(Line, Trimmed),
            (   sub_string(Trimmed, 0, 2, _, "# "),
                sub_string(Trimmed, 2, _, 0, Heading),
                trim_text(Heading, Description)
            ;   Description = Trimmed
            )
        )
    ;   Description = '-'
    ).

read_first_nonempty_line(In, Line) :-
    read_line_to_string(In, Current),
    (   Current == end_of_file
    ->  Line = end_of_file
    ;   trim_text(Current, Trimmed),
        Trimmed == ""
    ->  read_first_nonempty_line(In, Line)
    ;   Line = Current
    ).

trim_text(Text, Trimmed) :-
    (   string(Text)
    ->  TextString = Text
    ;   atom_string(Text, TextString)
    ),
    string_codes(TextString, Codes),
    trim_leading_codes(Codes, Codes1),
    reverse(Codes1, Reversed),
    trim_leading_codes(Reversed, Reversed1),
    reverse(Reversed1, Codes2),
    string_codes(Trimmed, Codes2).

trim_leading_codes([Code|Codes], Rest) :-
    memberchk(Code, [9, 10, 13, 32]),
    !,
    trim_leading_codes(Codes, Rest).
trim_leading_codes(Codes, Codes).

%% ---------------------------------------------------------------
%% Module loading and generic queries

load_pack(Base, Pack, ExpertFile, Module) :-
    format(atom(ExpertFile), '~a/~a/kb/expert.pl', [Base, Pack]),
    (   exists_file(ExpertFile)
    ->  true
    ;   format(atom(Message), "no expert pack '~w' (missing ~w)", [Pack, ExpertFile]),
        throw(zara_expert_error(Message))
    ),
    catch(load_files(ExpertFile, [imports([])]), LoadError,
          (   format(atom(Message), "failed to load ~w: ~w", [ExpertFile, LoadError]),
              throw(zara_expert_error(Message))
          )),
    absolute_file_name(ExpertFile, Absolute),
    (   module_property(Module, file(Absolute))
    ->  true
    ;   format(atom(Message), "no module found in ~w", [ExpertFile]),
        throw(zara_expert_error(Message))
    ).

module_has(Module, Name, Arity) :-
    functor(Head, Name, Arity),
    predicate_property(Module:Head, exported).

require_pred(Module, Name, Arity, Pack) :-
    (   module_has(Module, Name, Arity)
    ->  true
    ;   format(atom(Message),
               "pack '~w' does not provide ~w/~w (try: zara-expert query ~w GOAL)",
               [Pack, Name, Arity, Pack]),
        throw(zara_expert_error(Message))
    ).

query_command([Pack|GoalParts]) :-
    GoalParts \== [],
    script_base(Base),
    load_pack(Base, Pack, _ExpertFile, Module),
    atomic_list_concat(GoalParts, ' ', GoalText),
    run_query(Module, GoalText, Status),
    halt(Status).
query_command(_) :-
    usage,
    halt(2).

run_query(Module, GoalText, Status) :-
    catch(
        (   term_string(Goal, GoalText, [variable_names(VarNames)]),
            term_variables(Goal, Vars),
            maplist(name_for_var(VarNames), Vars, Names),
            (   Vars == []
            ->  (   Module:Goal
                ->  writeln(true), Status = 0
                ;   writeln(false), Status = 1
                )
            ;   findall(Vars, Module:Goal, Solutions),
                (   Solutions == []
                ->  writeln(false), Status = 1
                ;   forall(member(Solution, Solutions),
                           ( print_solution(Names, Solution), nl )),
                    Status = 0
                )
            )
        ),
        Error,
        (   print_query_error(Error),
            Status = 2
        )
    ).

name_for_var(VarNames, Var, Name) :-
    (   member(Name0=NamedVar, VarNames),
        Var == NamedVar
    ->  Name = Name0
    ;   Name = Var
    ).

print_solution([], []) :- !.
print_solution([Name|Names], [Value|Values]) :-
    format("~w = ~q", [Name, Value]),
    (   Names == []
    ->  true
    ;   write(', ')
    ),
    print_solution(Names, Values).

print_query_error(Error) :-
    (   catch(message_to_string(Error, Message), _, fail)
    ->  format(user_error, "query error: ~s~n", [Message])
    ;   format(user_error, "query error: ~w~n", [Error])
    ).

split_pair(Pair0, Key, Value) :-
    (   atom(Pair0)
    ->  atom_string(Pair0, PairText)
    ;   string(Pair0)
    ->  PairText = Pair0
    ;   term_string(Pair0, PairText)
    ),
    split_string(PairText, "=", "", [KeyText|ValueParts]),
    KeyText \== "",
    atom_string(Key, KeyText),
    atomic_list_concat(ValueParts, "=", ValueText),
    term_string(Value, ValueText).

observe_facts(Module, Facts) :-
    forall(member(Fact, Facts),
           ( split_pair(Fact, Key, Value),
             Module:observe(Key, Value) )).

resolve_diagnose_facts(Base, Pack, [], Facts) :- !,
    (   probe_command(Base, Pack, Cmd)
    ->  probe_facts(Cmd, Facts)
    ;   Facts = []
    ).
resolve_diagnose_facts(_, _, Facts, Facts).

print_hypothesis(Module, Hypothesis) :-
    format("hypothesis: ~w~n", [Hypothesis]),
    (   next_step_predicate(Module, Hypothesis, Probe)
    ->  format("  next probe: ~w~n", [Probe])
    ;   true
    ),
    (   module_has(Module, verification, 2),
        catch(Module:verification(Hypothesis, Verification), _, fail)
    ->  format("  verification: ~w~n", [Verification])
    ;   true
    ).

next_step_predicate(Module, Hypothesis, Probe) :-
    module_has(Module, next_probe, 2),
    catch(Module:next_probe(Hypothesis, Probe), _, fail).
next_step_predicate(Module, Hypothesis, Probe) :-
    module_has(Module, next_diagnostic, 2),
    catch(Module:next_diagnostic(Hypothesis, Probe), _, fail).

%% ---------------------------------------------------------------
%% Tests

parse_test_target([], all) :- !.
parse_test_target([all], all) :- !.
parse_test_target(['ALL'], all) :- !.
parse_test_target([Pack], pack(Pack)) :- !.
parse_test_target(_, _) :-
    usage,
    halt(2).

run_test_pack(Base, Pack, Status) :-
    (   pack_has_tests(Base, Pack)
    ->  format(atom(Goal),
               "cd '~a/~a' && swipl -q -t halt -g \"(run_tests -> halt(0) ; halt(1))\" tests/expert-tests.pl",
               [Base, Pack]),
        shell(Goal, Status)
    ;   format(atom(Message), "no tests/expert-tests.pl in pack '~w'", [Pack]),
        print_error_message(Message),
        Status = 2
    ).

run_all_tests(Base, Packs, Status) :-
    run_all_tests_(Base, Packs, 0, Status).

run_all_tests_(_, [], Status, Status).
run_all_tests_(Base, [Pack|Packs], Accum, Status) :-
    format("=== ~w ===~n", [Pack]),
    run_test_pack(Base, Pack, PackStatus),
    (   PackStatus =:= 0
    ->  Accum1 = Accum
    ;   Accum1 = 1
    ),
    run_all_tests_(Base, Packs, Accum1, Status).

%% ---------------------------------------------------------------
%% Interactive REPL

parse_repl_args([], none) :- !.
parse_repl_args([Pack], pack(Pack)) :-
    atom(Pack),
    \+ sub_atom(Pack, 0, 1, _, '-'),
    !.
parse_repl_args(_, _) :-
    usage,
    halt(2).

color_enabled :-
    \+ getenv('NO_COLOR', _),
    \+ getenv('ZARA_EXPERT_NO_COLOR', _),
    getenv('TERM', Term),
    Term \== 'dumb',
    Term \== ''.

repl_banner :-
    (   repl_color
    ->  format("~c[1;35mzara-expert repl~c[0m~n", [27, 27])
    ;   writeln("zara-expert repl")
    ),
    (   repl_pack(Pack)
    ->  format("active pack: ~w~n", [Pack])
    ;   writeln("no pack selected; type 'list' then 'use PACK'")
    ),
    writeln("type 'help' for commands, 'quit' to exit").

repl_prompt :-
    (   repl_pack(Pack)
    ->  (   repl_color
        ->  format("~c[1;36mzara-expert[~w]>~c[0m ", [27, Pack, 27])
        ;   format("zara-expert[~w]> ", [Pack])
        )
    ;   (   repl_color
        ->  format("~c[1;36mzara-expert>~c[0m ", [27])
        ;   format("zara-expert> ")
        )
    ),
    flush_output(user_output).

repl_loop(Base) :-
    repl_prompt,
    read_line_to_string(user_input, Line),
    (   Line == end_of_file
    ->  repl_bye
    ;   catch(repl_handle_line(Base, Line), Error, report_repl_error(Error)),
        repl_loop(Base)
    ).

report_repl_error(Error) :-
    (   nonvar(Error), Error = unwind(halt(Status))
    ->  halt(Status)
    ;   nonvar(Error), Error = unwind(abort)
    ->  halt(1)
    ;   nonvar(Error), Error = zara_expert_error(Message)
    ->  print_error_message(Message)
    ;   catch(message_to_string(Error, Message), _, fail)
    ->  print_error_message(Message)
    ;   format(user_error, "zara-expert: ~w~n", [Error])
    ).

repl_bye :-
    writeln("bye"),
    halt(0).

repl_handle_line(Base, Line) :-
    trim_text(Line, Trimmed),
    (   Trimmed == ""
    ->  true
    ;   split_string(Trimmed, " \t", " \t", [CommandText|ArgsText]),
        atom_string(Command, CommandText),
        repl_dispatch(Base, Command, ArgsText)
    ).

repl_dispatch(_, quit, _) :- !, repl_bye.
repl_dispatch(_, exit, _) :- !, repl_bye.
repl_dispatch(_, q, _) :- !, repl_bye.
repl_dispatch(_, help, _) :- !, repl_help.
repl_dispatch(_, '?', _) :- !, repl_help.
repl_dispatch(Base, packs, _) :- !, repl_list_packs(Base).
repl_dispatch(Base, list, _) :- !, repl_list_packs(Base).
repl_dispatch(Base, use, Args) :- !, repl_use(Base, Args).
repl_dispatch(Base, pack, Args) :- !, repl_use(Base, Args).
repl_dispatch(_, info, _) :- !, repl_info.
repl_dispatch(_, observe, Args) :- !, repl_observe(Args).
repl_dispatch(_, facts, _) :- !, repl_facts.
repl_dispatch(_, show, _) :- !, repl_facts.
repl_dispatch(Base, probes, _) :- !, repl_probes(Base).
repl_dispatch(_, diagnose, _) :- !, repl_diagnose.
repl_dispatch(_, reset, _) :- !, repl_reset.
repl_dispatch(_, query, Args) :- !, repl_query(Args).
repl_dispatch(Base, test, Args) :- !, repl_test(Base, Args).
repl_dispatch(_, clear, _) :- !, repl_clear.
repl_dispatch(_, Command, _) :- !,
    format("unknown command '~w'; type 'help' for commands~n", [Command]).

repl_help :-
    writeln("REPL commands:"),
    writeln("  list | packs             list available expert packs"),
    writeln("  use PACK                 load/switch to an expert pack"),
    writeln("  info                     show active pack, module and capabilities"),
    writeln("  observe K=V ...          observe facts into the active pack"),
    writeln("  facts | show             show observed facts"),
    writeln("  probes                   run active pack probes.sh and observe"),
    writeln("  diagnose                 print hypothesis/probe/verification"),
    writeln("  reset                    clear observed facts"),
    writeln("  query GOAL               run a Prolog goal against the active pack"),
    writeln("  test [all]               run model-free tests"),
    writeln("  clear                    clear terminal and redraw banner"),
    writeln("  help | ?                 show this help"),
    writeln("  quit | exit | q          leave the REPL").

repl_list_packs(Base) :-
    discover_packs(Base, Packs),
    forall(member(Pack, Packs), print_pack_line(Base, Pack)).

repl_use(Base, [PackText|_]) :- !,
    atom_string(Pack, PackText),
    load_repl_pack(Base, Pack),
    format("using ~w~n", [Pack]),
    repl_info.
repl_use(_, _) :-
    writeln("usage: use PACK").

load_repl_pack(Base, Pack) :-
    load_pack(Base, Pack, _ExpertFile, Module),
    (   module_has(Module, reset_facts, 0)
    ->  catch(Module:reset_facts, _, true)
    ;   true
    ),
    retractall(repl_pack(_)),
    assertz(repl_pack(Pack)),
    retractall(repl_module(_)),
    assertz(repl_module(Module)).

repl_info :-
    (   repl_pack(Pack),
        repl_module(Module)
    ->  script_base(Base),
        pack_description(Base, Pack, Description),
        findall(Flag, (member(Flag, [kb, tests, probes, readme]),
                       pack_feature(Base, Pack, Flag)), Flags),
        ( module_has(Module, fact, 2) -> FactStore = yes ; FactStore = no ),
        ( module_has(Module, hypothesis, 1) -> Diagnosis = yes ; Diagnosis = no ),
        format("pack: ~w~n", [Pack]),
        format("module: ~w~n", [Module]),
        format("features: ~w~n", [Flags]),
        format("fact store: ~w~n", [FactStore]),
        format("diagnose: ~w~n", [Diagnosis]),
        format("summary: ~w~n", [Description])
    ;   writeln("no pack selected; use 'list' and 'use PACK'")
    ).

repl_observe([]) :- !,
    writeln("usage: observe K=V ...").
repl_observe(Args) :-
    require_repl_module(Module, Pack),
    require_pred(Module, observe, 2, Pack),
    forall(member(Arg, Args),
           ( split_pair(Arg, Key, Value),
             Module:observe(Key, Value),
             format("observed ~w = ~w~n", [Key, Value]) )).

repl_facts :-
    require_repl_module(Module, _Pack),
    (   module_has(Module, fact, 2)
    ->  findall(Key-Value, Module:fact(Key, Value), Pairs0),
        sort(Pairs0, Pairs),
        (   Pairs == []
        ->  writeln("(no facts observed)")
        ;   forall(member(Key-Value, Pairs),
                   format("~w = ~w~n", [Key, Value]))
        )
    ;   writeln("active pack has no fact/2 store; use query GOAL")
    ).

repl_probes(Base) :-
    (   repl_pack(Pack)
    ->  true
    ;   writeln("no pack selected; use PACK"),
        fail
    ),
    (   probe_command(Base, Pack, Cmd)
    ->  probe_facts(Cmd, Lines),
        (   repl_module(Module),
            module_has(Module, observe, 2)
        ->  forall(member(Line, Lines),
                   ( split_pair(Line, Key, Value),
                     Module:observe(Key, Value),
                     format("observed ~w = ~w~n", [Key, Value]) ))
        ;   forall(member(Line, Lines), format("~s~n", [Line]))
        )
    ;   format("no probes.sh in pack '~w'~n", [Pack])
    ).

repl_diagnose :-
    require_repl_module(Module, _Pack),
    (   module_has(Module, hypothesis, 1)
    ->  findall(H, Module:hypothesis(H), Hypotheses0),
        sort(Hypotheses0, Hypotheses),
        (   Hypotheses == []
        ->  writeln("no hypothesis fires for the observed facts; add facts or author a new chain")
        ;   forall(member(H, Hypotheses), print_hypothesis(Module, H))
        )
    ;   writeln("active pack has no hypothesis/1; use query GOAL")
    ).

repl_reset :-
    require_repl_module(Module, _Pack),
    (   module_has(Module, reset_facts, 0)
    ->  catch(Module:reset_facts, Error,
              ( format("reset failed: ~w~n", [Error]), true )),
        writeln("facts reset")
    ;   writeln("active pack has no fact store")
    ).

repl_query([]) :- !,
    writeln("usage: query GOAL").
repl_query(Args) :-
    require_repl_module(Module, _Pack),
    atomic_list_concat(Args, ' ', GoalText),
    run_query(Module, GoalText, _Status).

repl_test(Base, [all]) :- !,
    discover_packs(Base, Packs),
    include(pack_has_tests(Base), Packs, TestPacks),
    run_all_tests(Base, TestPacks, Status),
    (   Status =:= 0
    ->  length(TestPacks, Count),
        format("tests: ~w pack(s) green~n", [Count])
    ;   writeln("tests: failures present")
    ).
repl_test(Base, []) :- !,
    (   repl_pack(Pack)
    ->  run_test_pack(Base, Pack, Status),
        ( Status =:= 0 -> format("tests: ~w green~n", [Pack])
        ; format("tests: ~w failed~n", [Pack]) )
    ;   writeln("no pack selected; use PACK or 'test all'")
    ).
repl_test(Base, [PackText|_]) :- !,
    atom_string(Pack, PackText),
    run_test_pack(Base, Pack, Status),
    ( Status =:= 0 -> format("tests: ~w green~n", [Pack])
    ; format("tests: ~w failed~n", [Pack]) ).

repl_clear :-
    (   repl_color
    ->  format("~c[2J~c[H", [27, 27])
    ;   nl
    ),
    repl_banner.

require_repl_module(Module, Pack) :-
    (   repl_module(Module),
        repl_pack(Pack)
    ->  true
    ;   writeln("no pack selected; use 'list' and 'use PACK'"),
        fail
    ).

%% ---------------------------------------------------------------
%% Diagnostics helpers

parse_diagnose_args([First|Rest], Pack, Facts) :-
    (   sub_atom(First, _, 1, _, '=')
    ->  Pack = 'quasar-ui',
        Facts = [First|Rest]
    ;   Pack = First,
        Facts = Rest
    ).
parse_diagnose_args([], 'quasar-ui', []).

%% open_obs/close_obs: style-check observations come from --obs-file or stdin.
open_obs(user_input, user_input) :- !.
open_obs(File, In) :-
    open(File, read, In).

close_obs(user_input, _) :- !.
close_obs(_, In) :-
    close(In).

%% read_observations(+Stream, -Obs): parse gate TSV lines into
%% obs(Language, Kind, Path, Line, Text) terms. Each line:
%%   LANGUAGE \t KIND \t PATH \t LINE [\t TEXT]
%% file_added lines carry LINE=0 and omit TEXT. Malformed lines are
%% reported on stderr and skipped rather than failing silently.
read_observations(In, Obs) :-
    read_line_to_string(In, Line),
    (   Line == end_of_file -> Obs = []
    ;   Line == "" -> read_observations(In, Obs)
    ;   (   parse_obs_line(Line, Term)
        ->  Obs = [Term | Tail]
        ;   format(user_error, "style-check: skipping malformed observation line: ~w~n", [Line]),
            Obs = Tail
        ),
        read_observations(In, Tail)
    ).

parse_obs_line(Line, obs(Language, Kind, Path, LineNum, Text)) :-
    split_string(Line, "\t", "", Parts),
    (   Parts = [LangS, KindS, PathS, LineS, TextS | ExtraText]
    ->  atomic_list_concat([TextS | ExtraText], "\t", TextJoined)
    ;   Parts = [LangS, KindS, PathS, LineS],
        TextJoined = ""
    ),
    atom_string(Language, LangS),
    atom_string(Kind, KindS),
    atom_string(Path, PathS),
    number_string(LineNum, LineS),
    atom_string(Text, TextJoined).

%% report_style_findings(+Findings): human/agent-readable report; exit 1
%% when any finding fired so the git gate can reject the commit.
report_style_findings([]) :- !,
    writeln("style-check: clean (no findings)"),
    halt(0).
report_style_findings(Findings) :-
    forall(member(Finding, Findings),
           format("~a [~a] ~a:~w  ~a~n",
                  [Finding.id, Finding.language, Finding.path,
                   Finding.line, Finding.preferred])),
    length(Findings, Count),
    format("style-check: ~w style finding(s) - commit rejected~n", [Count]),
    halt(1).

%% positional_args(+Args, -Positionals): drops '--flag value' pairs
%% (swipl pre-splits '--opt=value'), leaving bare positionals.
positional_args([], []).
positional_args([Flag, _Value | Rest], Positionals) :-
    sub_atom(Flag, 0, 2, _, '--'), !,
    positional_args(Rest, Positionals).
positional_args([Other | Rest], [Other | Positionals]) :-
    positional_args(Rest, Positionals).

%% option_value(Name, Args, Value): swipl pre-splits --name=VALUE into
%% [--name, VALUE], so accept both the split and the joined forms.
option_value(Name, Args, Value) :-
    format(atom(Flag), '--~a', [Name]),
    append(_, [Flag, Value | _], Args), !.
option_value(Name, Args, Value) :-
    format(atom(Prefix), '--~a=', [Name]),
    member(Arg, Args),
    atom_concat(Prefix, Value, Arg), !.

%% probe_command(Base, Pack, Cmd): shell command that emits the pack's
%% K=V observation facts, when the pack ships probes.sh.
probe_command(Base, Pack, Cmd) :-
    format(atom(Probes), '~a/~a/probes.sh', [Base, Pack]),
    exists_file(Probes),
    format(atom(Cmd), "sh '~a'", [Probes]).

%% probe_facts(Cmd, Facts): run Cmd, collect its non-empty output lines.
probe_facts(Cmd, Facts) :-
    setup_call_cleanup(open(pipe(Cmd), read, In),
                       read_probes(In, Facts),
                       close(In)).

read_probes(In, Facts) :-
    read_line_to_string(In, Line),
    (   Line == end_of_file
    ->  Facts = []
    ;   trim_text(Line, Trimmed),
        Trimmed == ""
    ->  read_probes(In, Facts)
    ;   Facts = [Line | Tail],
        read_probes(In, Tail)
    ).

%% ---------------------------------------------------------------
%% Scaffolding

safe_pack_name(Name) :-
    atom(Name),
    atom_codes(Name, Codes),
    Codes \== [],
    Codes = [First|_],
    First =\= 45,
    forall(member(Code, Codes),
           ( ( Code >= 97, Code =< 122 )
           ; ( Code >= 48, Code =< 57 )
           ; Code =:= 45
           ; Code =:= 95
           )).

module_safe_name(Name, SafeName) :-
    atom_chars(Name, Chars),
    maplist(module_safe_char, Chars, SafeChars),
    atom_chars(SafeName, SafeChars).

module_safe_char('-', '_') :- !.
module_safe_char(Char, Char).

%% scaffold(Name, Kind): minimal pack skeleton; the agent fills the KB.
scaffold(Name, Kind) :-
    (   safe_pack_name(Name)
    ->  true
    ;   format(atom(Message), "invalid pack name '~w' (use lowercase kebab-case)", [Name]),
        throw(zara_expert_error(Message))
    ),
    Dir = '.zara/experts',
    format(atom(PackDir), '~a/~a', [Dir, Name]),
    (   exists_directory(PackDir)
    ->  format(atom(Message), "pack '~w' already exists", [Name]),
        throw(zara_expert_error(Message))
    ;   true
    ),
    format(atom(Kb), '~a/kb', [PackDir]),
    format(atom(Tests), '~a/tests', [PackDir]),
    make_directory_path(Kb),
    make_directory_path(Tests),
    module_safe_name(Name, SafeName),
    format(atom(Module), 'dotfiles_~a_expert', [SafeName]),
    format(atom(Expert), '~a/kb/expert.pl', [PackDir]),
    format(atom(TestsFile), '~a/tests/expert-tests.pl', [PackDir]),
    format(atom(ProbesFile), '~a/probes.sh', [PackDir]),
    open(Expert, write, S1),
    format(S1, "%% ~a expert: authored rules over ~a concerns.~n", [Name, Kind]),
    format(S1, "%% Model-free; tests are the gate. See .zara/experts/AGENTS.md.~n", []),
    format(S1, ":- module(~a, [ fact/2, observe/2, reset_facts/0, hypothesis/1, next_probe/2, verification/2 ]).~n~n", [Module]),
    format(S1, ":- dynamic fact/2.~n~n", []),
    format(S1, "observe(Key, Value) :-~n    retractall(fact(Key, _)),~n    assertz(fact(Key, Value)).~n~n", []),
    format(S1, "reset_facts :- retractall(fact(_, _)).~n~n", []),
    format(S1, "hypothesis(example_hypothesis) :-~n    fact(example_key, example_value).~n~n", []),
    format(S1, "next_probe(example_hypothesis, inspect_example).~n", []),
    format(S1, "verification(example_hypothesis, example_remediation_verified).~n", []),
    close(S1),
    open(TestsFile, write, S2),
    format(S2, ":- use_module(library(plunit)).~n:- use_module('../kb/expert').~n~n", []),
    format(S2, ":- begin_tests(~a, [setup(reset_facts), cleanup(reset_facts)]).~n~n", [Module]),
    format(S2, "test(example_chain) :-~n    observe(example_key, example_value),~n    hypothesis(example_hypothesis),~n    next_probe(example_hypothesis, inspect_example),~n    verification(example_hypothesis, example_remediation_verified).~n~n", []),
    format(S2, "test(reset_clears_facts) :-~n    observe(example_key, example_value),~n    reset_facts,~n    \\+ fact(example_key, _).~n~n", []),
    format(S2, ":- end_tests(~a).~n~n", [Module]),
    format(S2, ":- initialization(main, main).~nmain :- (run_tests -> halt(0) ; halt(1)).~n", []),
    close(S2),
    open(ProbesFile, write, S3),
    format(S3, "#!/usr/bin/env bash~n", []),
    format(S3, "# Emits K=V observation facts for the ~a expert pack. Read-only.~n", [Name]),
    format(S3, "set -u~n", []),
    format(S3, "echo \"example_key=example_value\"~n", []),
    close(S3),
    format(atom(ChmodCommand), "chmod +x '~a'", [ProbesFile]),
    shell(ChmodCommand, _).

:- initialization(main, main).
