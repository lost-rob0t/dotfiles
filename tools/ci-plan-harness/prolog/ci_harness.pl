%% ci_harness.pl — custom prolog-rlm harness over the project KB.
%%
%% argv: Command InputJson OutputJson
%%   validate-plan  parse/validate a typed plan through prolog-rlm rlm_plan
%%   build-plan     build and validate a typed plan from selected plan ids
%%   project-kb     export the project KB snapshot and facts

:- use_module(library(http/json)).
:- use_module(library(lists)).
:- use_module(library(rlm_plan)).

:- prolog_load_context(directory, ScriptDir),
   atomic_list_concat([ScriptDir, '/../.prolog/kb/harness.pl'], ProjectKBFile),
   load_files(ProjectKBFile, [if(true)]).

:- initialization(main, main).

main :-
    catch(main_status(Status),
          Exception,
          (   format(user_error, "harness fatal: ~q~n", [Exception]),
              Status = 2
          )),
    halt(Status).

main_status(Status) :-
    (   main_
    ->  Status = 0
    ;   Status = 1
    ).

main_ :-
    current_prolog_flag(argv, [Command, InputPath, OutputPath]),
    !,
    dispatch(Command, InputPath, OutputPath).
main_ :-
    current_prolog_flag(argv, Argv),
    format(user_error,
           "usage: ci_harness.pl <command> <input.json> <output.json> (got ~q)~n",
           [Argv]),
    throw(invalid_argv(Argv)).

dispatch('validate-plan', InputPath, OutputPath) :-
    !,
    read_json_file(InputPath, Input),
    validate_plan_command(Input, Result),
    write_json_file(OutputPath, Result).
dispatch('build-plan', InputPath, OutputPath) :-
    !,
    read_json_file(InputPath, Input),
    build_plan_command(Input, Result),
    write_json_file(OutputPath, Result).
dispatch('project-kb', _InputPath, OutputPath) :-
    !,
    project_kb_command(Result),
    write_json_file(OutputPath, Result).
dispatch(Command, _, _) :-
    throw(unknown_command(Command)).

read_json_file(Path, Dict) :-
    setup_call_cleanup(
        open(Path, read, Stream),
        json_read_dict(Stream, Dict),
        close(Stream)
    ).

write_json_file(Path, Dict) :-
    setup_call_cleanup(
        open(Path, write, Stream),
        json_write_dict(Stream, Dict),
        close(Stream)
    ).

plan_capabilities(Capabilities) :-
    findall(tool(Tool),
            ci_project_kb:harness_fact(typed_plan_tool(Tool)),
            Capabilities).

%% validate-plan ------------------------------------------------------------

validate_plan_command(Input, Result) :-
    catch(plan_input_dict(Input, PlanDict),
          Exception,
          ( format(string(Msg), "invalid plan input: ~q", [Exception]),
            error_result(Msg, null, Result)
          )),
    (   var(Result)
    ->  parse_and_validate_plan(PlanDict, Result)
    ;   true
    ).

plan_input_dict(Input, PlanDict) :-
    (   get_dict(plan_text, Input, PlanText),
        string(PlanText)
    ->  atom_json_dict(PlanText, PlanDict, []),
        is_dict(PlanDict)
    ;   get_dict(plan, Input, PlanDict),
        is_dict(PlanDict)
    ->  true
    ;   throw(missing_plan_object)
    ).

parse_and_validate_plan(PlanDict, Result) :-
    (   is_dict(PlanDict)
    ->  true
    ;   throw(plan_must_be_object(PlanDict))
    ),
    rlm_plan:plan_parse(PlanDict, ParseOutcome),
    (   ParseOutcome = ok(Plan)
    ->  plan_capabilities(Capabilities),
        rlm_plan:plan_validate(Plan, Capabilities, default, ValidateOutcome),
        handle_validate_outcome(ValidateOutcome, PlanDict, Result)
    ;   ParseOutcome = error(Error),
        format_plan_error(Error, Message),
        error_result(Message, PlanDict, Result)
    ;   format(string(Message), "unexpected parse outcome: ~q", [ParseOutcome]),
        error_result(Message, PlanDict, Result)
    ).

handle_validate_outcome(ok(Validated), PlanDict, Result) :-
    (   is_dict(Validated),
        get_dict(estimate, Validated, Estimate),
        is_dict(Estimate),
        get_dict(steps, Estimate, Steps),
        get_dict(tool_calls, Estimate, ToolCalls)
    ->  success_result(PlanDict, Steps, ToolCalls, Result)
    ;   success_result(PlanDict, null, null, Result)
    ).
handle_validate_outcome(error(Error), PlanDict, Result) :-
    format_plan_error(Error, Message),
    error_result(Message, PlanDict, Result).

success_result(PlanDict, Steps, ToolCalls,
               _{valid:true,
                 error:null,
                 plan:PlanDict,
                 estimate:_{steps:Steps, tool_calls:ToolCalls}}).

error_result(Message, PlanValue,
             _{valid:false,
               error:Message,
               plan:PlanValue,
               estimate:null}).

format_plan_error(Error, Message) :-
    catch(format(string(Message), '~q', [Error]),
          _,
          Message = "plan validation error").

%% build-plan ---------------------------------------------------------------

build_plan_command(Input, Result) :-
    catch(build_plan_input(Input, Selected, Changed), Exception,
          ( format(string(Msg), "invalid build-plan input: ~q", [Exception]),
            error_result(Msg, null, Result)
          )),
    (   var(Result)
    ->  (   Selected == []
        ->  error_result("no selected plans to build", null, Result)
        ;   build_typed_plan_dict(Selected, Changed, PlanDict),
            parse_and_validate_plan(PlanDict, Result)
        )
    ;   true
    ).

build_plan_input(Input, Selected, Changed) :-
    get_dict(selected_plans, Input, Selected0),
    is_list(Selected0),
    maplist(plan_id_string, Selected0, Selected),
    (   get_dict(changed_files, Input, Changed0),
        is_list(Changed0)
    ->  maplist(plan_id_string, Changed0, Changed)
    ;   Changed = []
    ).

plan_id_string(Value, String) :-
    (   string(Value)
    ->  String = Value
    ;   atom_string(String, Value)
    ).

build_typed_plan_dict(Selected, _Changed, PlanDict) :-
    length(Selected, Count),
    findall(Step,
            ( between(1, Count, Index),
              nth1(Index, Selected, PlanId),
              format(atom(Bind), "p~d", [Index]),
              Step = _{op:"tool",
                       name:"ci_run_plan",
                       args:_{plan:PlanId},
                       bind:Bind}
            ),
            Steps),
    Final = _{op:"final", value:_{selected_plans:Selected}},
    append(Steps, [Final], AllSteps),
    PlanDict = _{steps:AllSteps}.

%% project-kb ---------------------------------------------------------------

project_kb_command(Result) :-
    ci_project_kb:project_kb_snapshot(Snapshot, Facts0),
    maplist(fact_string, Facts0, Facts),
    Result = _{snapshot:Snapshot, facts:Facts}.

fact_string(Fact, String) :-
    format(string(String), '~q', [Fact]).
