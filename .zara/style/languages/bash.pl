:- module(dotfiles_bash_style,
    [ style_revision/1,
      style_rule/3,
      style_provenance/4,
      style_finding/6
    ]).

style_revision('dotfiles-bash-style-v2').

style_rule(inspection, source_is_inert_data, true).
style_rule(inspection, source_before_analysis, false).
style_rule(safety, quote_expansions_by_default, true).
style_rule(safety, destructive_path_expansion_quoting, true).
style_rule(verification, repair_success_requires_fresh_parser_evidence, true).

style_provenance(inspection,
                 '.zara/experts/bash/kb/expert.pl',
                 canonical_expert,
                 'dotfiles-bash-style-v2').
style_provenance(safety,
                 '.zara/experts/bash/kb/expert.pl',
                 canonical_expert,
                 'dotfiles-bash-style-v2').
style_provenance(verification,
                 '.zara/experts/bash/kb/expert.pl',
                 canonical_expert,
                 'dotfiles-bash-style-v2').

%% style_finding(+Obs, -Category, -Key, -Path, -Line, -Preferred)
%%
%% Mechanical gate findings over added-line observations
%% obs(bash, added_line, Path, Line, Text) emitted by the style gate.
%% v2 adds the destructive-command quoting check as the first model-free
%% bash gate rule; new issue classes land here the same way.

style_finding(obs(bash, added_line, Path, Line, Text),
              safety, destructive_path_expansion_quoting, Path, Line,
              'quote path expansions in rm/mv/cp; an unquoted $VAR splits on spaces (bash style: quote_expansions_by_default)') :-
    trimmed(Text, T),
    destructive_command(T),
    has_unquoted_dollar(T).

%% --- helpers ---------------------------------------------------------------

destructive_command(T) :-
    atom_concat('rm ', _, T).
destructive_command(T) :-
    atom_concat('mv ', _, T).
destructive_command(T) :-
    atom_concat('cp ', _, T).

%% has_unquoted_dollar(+Atom): true when a '$' appears outside single or
%% double quotes. Quote-parity scan; escape sequences inside quotes skip
%% the next character.
has_unquoted_dollar(T) :-
    atom_codes(T, Codes),
    scan_dollar(Codes, none).

scan_dollar([36 | _], none) :- !.
scan_dollar([34 | Rest], none) :- !,
    scan_dollar(Rest, double).
scan_dollar([34 | Rest], double) :- !,
    scan_dollar(Rest, none).
scan_dollar([39 | Rest], none) :- !,
    scan_dollar(Rest, single).
scan_dollar([39 | Rest], single) :- !,
    scan_dollar(Rest, none).
scan_dollar([92, _ | Rest], Quote) :- Quote \== none, !,
    scan_dollar(Rest, Quote).
scan_dollar([_ | Rest], Quote) :-
    scan_dollar(Rest, Quote).

text_atom(Text, Atom) :-
    atom_string(Atom, Text).

trimmed(Text, TrimmedAtom) :-
    text_atom(Text, A),
    atom_codes(A, Codes),
    skip_space(Codes, HeadTrimmed),
    reverse(HeadTrimmed, Reversed),
    skip_space(Reversed, TailTrimmed),
    reverse(TailTrimmed, TrimmedCodes),
    atom_codes(TrimmedAtom, TrimmedCodes).

skip_space([Code | Rest], Out) :- space(Code), !,
    skip_space(Rest, Out).
skip_space(Codes, Codes).

space(32).
space(9).
