-module('ranked_pairs_test').
-author('Kevin C. Baird').

-include_lib("eunit/include/eunit.hrl").

% Ranked Pairs
% Taken from http://wiki.electorama.com/wiki/Ranked_Pairs

ranked_pairs_test_() ->
    [
        fun tn_capital_winner_case/0,
        fun tn_capital_rankings_case/0,
        fun ambiguity_resolution_winner_case/0,
        fun ambiguity_resolution_rankings_case/0,
        fun limit_case_winner_case/0,
        fun limit_case_rankings_case/0
    ].

tn_capital_winner_case() ->
    Winner = consensus:ranked_pairs_winner(tn_ballots()),
    ?assertEqual(nashville, Winner).

tn_capital_rankings_case() ->
    Rankings = consensus:ranked_pairs_rankings(tn_ballots()),
    ?assertEqual([nashville, chattanooga, knoxville, memphis], Rankings).

ambiguity_resolution_winner_case() ->
    Winner = consensus:ranked_pairs_winner(ambiguity_resolution_ballots()),
    ?assertEqual(a, Winner).

ambiguity_resolution_rankings_case() ->
    Rankings = consensus:ranked_pairs_rankings(ambiguity_resolution_ballots()),
    ?assertEqual([a, b, c], Rankings).

limit_case_winner_case() ->
    Winner = consensus:ranked_pairs_winner(limit_case_ballots()),
    ?assertEqual(c, Winner).

limit_case_rankings_case() ->
    Rankings = consensus:ranked_pairs_rankings(limit_case_ballots()),
    ?assertEqual([c, a, b], Rankings).

%%% PRIVATE FUNCTIONS

% https://wiki.electorama.com/wiki/Ranked_Pairs#An_Example
tn_ballots() ->
    lists:flatten([
        lists:duplicate(42, ballot([memphis, nashville, chattanooga, knoxville])),
        lists:duplicate(26, ballot([nashville, chattanooga, knoxville, memphis])),
        lists:duplicate(15, ballot([chattanooga, knoxville, nashville, memphis])),
        lists:duplicate(17, ballot([knoxville, chattanooga, nashville, memphis]))
    ]).

% https://wiki.electorama.com/wiki/Ranked_Pairs#Ambiguity_Resolution_Example
% A > B 68%, B > C 72%, C > A 52%; lock B>C and A>B, skip C>A.
ambiguity_resolution_ballots() ->
    lists:flatten([
        lists:duplicate(40, ballot([a, b, c])),
        lists:duplicate(8, ballot([a, c, b])),
        lists:duplicate(32, ballot([b, c, a])),
        lists:duplicate(20, ballot([c, a, b]))
    ]).

% https://wiki.electorama.com/wiki/Ranked_Pairs#A_Limit_case
% A>B 97% (locked), C>A 52% (locked), B>C 51% (not locked since there is a cycle).
limit_case_ballots() ->
    lists:flatten([
        lists:duplicate(48, ballot([a, b, c])),
        lists:duplicate(3, ballot([b, c, a])),
        lists:duplicate(49, ballot([c, a, b]))
    ]).

ballot(L) -> ballot:make(L).
