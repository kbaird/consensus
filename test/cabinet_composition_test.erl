-module('cabinet_composition_test').
-author('Kevin C. Baird').

-include_lib("eunit/include/eunit.hrl").

% cabinet_composition

cabinet_composition_test_() ->
    % Cf. Lijphart, Arend, _Patterns of Democracy_, 1999. pg93.
    [
        fun cabinet_composition_mwc_case/0,
        fun cabinet_composition_ms_case/0,
        fun cabinet_composition_bp_case/0,
        fun cabinet_composition_mr_case/0,
        fun cabinet_composition_mcw_case/0,
        fun cabinet_composition_pvc_case/0,
        % TODO/NOTE: The interesting thing about the Israeli results are the divisions of parties
        % along lines other than a simple left-right continuum, most notably
        % 1. Arab vs. Jewish identity, and
        % 2. religious vs. secular (typically within Jewish parties)
        % This seems to reveal limits in the book's theoretical models
        % (or my understanding of them).
        fun cabinet_composition_2026_israel_blocs_case/0,
        fun cabinet_composition_2026_israel_parties_case/0
    ].

cabinet_composition_mwc_case() ->
    Cabinet = consensus:cabinet_composition(minimal_winning_coalition, parliament()),
    Cabinet = consensus:cabinet_composition(minimum_winning_coalition, parliament()),
    Cabinet = consensus:cabinet_composition(mwc, parliament()),
    ?assertEqual([abc(), ade(), bcd(), be(), ce()], Cabinet).

cabinet_composition_ms_case() ->
    Cabinet = consensus:cabinet_composition(minimal_size, parliament()),
    Cabinet = consensus:cabinet_composition(minimum_size, parliament()),
    Cabinet = consensus:cabinet_composition(ms, parliament()),
    ?assertEqual([ade()], Cabinet).

cabinet_composition_bp_case() ->
    Cabinet = consensus:cabinet_composition(bargaining_proposition, parliament()),
    Cabinet = consensus:cabinet_composition(bp, parliament()),
    ?assertEqual([be(), ce()], Cabinet).

cabinet_composition_mr_case() ->
    Cabinet = consensus:cabinet_composition(minimal_range, parliament()),
    Cabinet = consensus:cabinet_composition(minimum_range, parliament()),
    Cabinet = consensus:cabinet_composition(mr, parliament()),
    ?assertEqual(mr_pvc_cabinet(), Cabinet).

cabinet_composition_mcw_case() ->
    AllPartyNames = all_party_names(),
    Cabinet = consensus:cabinet_composition(minimal_connected_winning, parliament(), AllPartyNames),
    Cabinet = consensus:cabinet_composition(minimum_connected_winning, parliament(), AllPartyNames),
    Cabinet = consensus:cabinet_composition(mcw, parliament(), AllPartyNames),
    ?assertEqual([abc(), bcd(), cde()], Cabinet).

cabinet_composition_pvc_case() ->
    Cabinet = consensus:cabinet_composition(policy_viable_coalition, parliament()),
    Cabinet = consensus:cabinet_composition(pvc, parliament()),
    ?assertEqual(mr_pvc_cabinet(), Cabinet).

% https://en.wikipedia.org/wiki/2026_Israeli_legislative_election
% The by-bloc result in the 120-seat Knesset. The blocs are ordered
% left-to-right as Arab parties, Eisenkot bloc, Netanyahu bloc. No bloc holds
% a majority: 53 + 48 + 19 = 120, and the smallest winning combination is the
% 67-seat Eisenkot + Arab pairing.
cabinet_composition_2026_israel_blocs_case() ->
    Parliament = israel2026_blocs(),
    AllBlocNames = israel2026_bloc_names(),
    ?assertEqual(israel2026_bloc_mwc_cabinet(),
                 consensus:cabinet_composition(mwc, Parliament)),
    ?assertEqual(israel2026_bloc_mwc_cabinet(),
                 consensus:cabinet_composition(bp, Parliament)),
    ?assertEqual([[arab_bloc(), eisenkot_bloc()]],
                 consensus:cabinet_composition(ms, Parliament)),
    ?assertEqual(israel2026_bloc_mr_pvc_cabinet(),
                 consensus:cabinet_composition(mr, Parliament)),
    ?assertEqual(israel2026_bloc_mr_pvc_cabinet(),
                 consensus:cabinet_composition(mcw, Parliament, AllBlocNames)),
    ?assertEqual(israel2026_bloc_mr_pvc_cabinet(),
                 consensus:cabinet_composition(pvc, Parliament)).

% https://en.wikipedia.org/wiki/2026_Israeli_legislative_election
% The 11 parties that won seats in the 120-seat Knesset. Party names are
% single letters ordered left-to-right because consensus_cabinet:range/1 and
% consensus_cabinet:is_contiguous/2 interpret names as positions.
% The 61-seat majority requires at least four parties: the largest possible
% three-party total is 27 + 21 + 12 = 60.
cabinet_composition_2026_israel_parties_case() ->
    Parliament = israel2026_parties(),
    AllPartyNames = israel2026_party_names(),
    ?assertEqual([[yashar(), together(), yisrael_beiteinu(), likud()]],
                 consensus:cabinet_composition(mr, Parliament)),
    ?assertEqual([[joint_list(), democrats(), raam(), yashar(),
                   together(), yisrael_beiteinu()],
                  [yashar(), together(), yisrael_beiteinu(), likud()],
                  [together(), yisrael_beiteinu(), likud(),
                   utj(), shas(), religious_zionism()]],
                 consensus:cabinet_composition(mcw, Parliament, AllPartyNames)),
    BpCabinets = consensus:cabinet_composition(bp, Parliament),
    ?assertEqual(35, length(BpCabinets)),
    ?assert(lists:all(fun(Cabinet) -> length(Cabinet) =:= 4 end, BpCabinets)),
    MsCabinets = consensus:cabinet_composition(ms, Parliament),
    ?assertEqual(45, length(MsCabinets)),
    ?assert(lists:all(fun(Cabinet) -> israel2026_seat_total(Cabinet) =:= 61 end,
                      MsCabinets)),
    ?assertEqual(220, length(consensus:cabinet_composition(mwc, Parliament))).

%%% PRIVATE FUNCTIONS

abc() -> [<<"a">>, <<"b">>, <<"c">>].

ade() -> [<<"a">>, <<"d">>, <<"e">>].

bcd() -> [<<"b">>, <<"c">>, <<"d">>].

be() -> [<<"b">>, <<"e">>].

ce() -> [<<"c">>, <<"e">>].

cde() -> [<<"c">>, <<"d">>, <<"e">>].

mr_pvc_cabinet() -> [abc(), bcd(), ce()].

all_party_names() -> [<<"a">>, <<"b">>, <<"c">>, <<"d">>, <<"e">>].

parliament() -> [
    consensus_party:make(<<"a">>, 8),
    consensus_party:make(<<"b">>, 21),
    consensus_party:make(<<"c">>, 26),
    consensus_party:make(<<"d">>, 12),
    consensus_party:make(<<"e">>, 33)
].

% 2026 Israeli legislative election party names, ordered left-to-right.
% https://en.wikipedia.org/wiki/2026_Israeli_legislative_election
joint_list()        -> <<"a">>.
democrats()         -> <<"b">>.
raam()              -> <<"c">>.
yashar()            -> <<"d">>.
together()          -> <<"e">>.
yisrael_beiteinu()  -> <<"f">>.
likud()             -> <<"g">>.
utj()               -> <<"h">>.
shas()              -> <<"i">>.
religious_zionism() -> <<"j">>.
otzma_yehudit()     -> <<"k">>.

% By-bloc seat totals, ordered left-to-right.
% https://en.wikipedia.org/wiki/2026_Israeli_legislative_election
arab_bloc()      -> <<"a">>.
eisenkot_bloc()  -> <<"b">>.
netanyahu_bloc() -> <<"c">>.

israel2026_blocs() -> [
    consensus_party:make(arab_bloc(), 19),
    consensus_party:make(eisenkot_bloc(), 48),
    consensus_party:make(netanyahu_bloc(), 53)
].

israel2026_bloc_names() ->
    [arab_bloc(), eisenkot_bloc(), netanyahu_bloc()].

israel2026_bloc_mwc_cabinet() ->
    [[arab_bloc(), eisenkot_bloc()],
     [arab_bloc(), netanyahu_bloc()],
     [eisenkot_bloc(), netanyahu_bloc()]].

israel2026_bloc_mr_pvc_cabinet() ->
    [[arab_bloc(), eisenkot_bloc()],
     [eisenkot_bloc(), netanyahu_bloc()]].

israel2026_party_results() -> [
    {joint_list(), 11},
    {democrats(), 8},
    {raam(), 8},
    {yashar(), 21},
    {together(), 12},
    {yisrael_beiteinu(), 7},
    {likud(), 27},
    {utj(), 7},
    {shas(), 6},
    {religious_zionism(), 6},
    {otzma_yehudit(), 7}
].

israel2026_parties() ->
    [ consensus_party:make(Name, Seats) ||
      {Name, Seats} <- israel2026_party_results() ].

israel2026_party_names() ->
    [ Name || {Name, _Seats} <- israel2026_party_results() ].

israel2026_seat_total(Cabinet) ->
    SeatsByName = maps:from_list(israel2026_party_results()),
    lists:sum([ maps:get(Name, SeatsByName) || Name <- Cabinet ]).
