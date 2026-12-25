-module('largest_remainder_test').
-author('Kevin C. Baird').

-include_lib("eunit/include/eunit.hrl").

% https://en.wikipedia.org/wiki/Largest_remainder_method
% Also called Hare-Niemeyer
% (https://www.bundeswahlleiterin.de/en/service/glossar/h/hare-niemeyer.html)
% Presently, the seats in the Länder parliaments of Berlin, Brandenburg,
% Hessen, Mecklenburg-Vorpommern, Sachsen-Anhalt and Thüringen are distributed
% according to the system of Hare/Niemeyer (in Nordrhein-Westfalen until the
% latest election to the Land parliament in 2005).
% Rheinland-Pfalz used Hare/Niemeyer until the 2011 Landtag election and has
% used Sainte-Laguë/Schepers since then (official RLP election site,
% wahlen.rlp.de); the Bundeswahlleiter Hare/Niemeyer glossary (last update
% 17 July 2026) still erroneously lists Rheinland-Pfalz.
largest_remainder_test_() ->
    [
        fun largest_remainder_basic_case/0,
        fun largest_remainder_2023_hessian_state_parliament_case/0,
        fun largest_remainder_2024_brandenburg_state_parliament_case/0,
        fun largest_remainder_2024_thuringian_state_parliament_case/0,
        fun largest_remainder_2026_berlin_state_parliament_case/0,
        fun largest_remainder_2026_mecklenburg_vorpommern_state_parliament_case/0,
        fun largest_remainder_2026_saxony_anhalt_state_parliament_case/0,
        fun largest_remainder_max_seats_case/0,
        fun largest_remainder_wikipedia_eleven_seat_case/0
    ].

assert_default_threshold(Votes, NumberOfSeats) ->
    rankings_test_helpers:assert_default_threshold_matches(
        Votes, NumberOfSeats, fun consensus:largest_remainder_rankings/2,
        fun consensus:largest_remainder_rankings/3).

basic_votes() ->
    [ {a, 100000}, {b, 80000}, {c, 30000}, {d, 20000} ].

largest_remainder_basic_case() ->
    Votes    = basic_votes(),
    Rankings = consensus:largest_remainder_rankings(Votes, 8),
    assert_default_threshold(Votes, 8),
    ?assertEqual([{a, 3, 3.47}, {b, 3, 2.78}, {c, 1, 1.04}, {d, 1, 0.69}], Rankings).

% https://en.wikipedia.org/wiki/2023_Hessian_state_election
% Hessen's Landtag has 110 base seats allocated by Hare-Niemeyer among lists
% with at least 5% of valid party-list votes; overhang and leveling seats grew
% it to 133 in 2023 (9 CDU overhang, 14 leveling), and the final statewide
% Hare-Niemeyer apportionment reproduces the official totals.
largest_remainder_2023_hessian_state_parliament_case() ->
    Votes     = [
                 {cdu, 972876},
                 {grn, 416035},
                 {spd, 424587},
                 {afd, 518763},
                 {fdp, 141644},
                 {lnk, 86842},
                 {fw, 98283},
                 {tierschutzpartei, 43341},
                 {partei, 23678},
                 {piraten, 8618},
                 {oedp, 5906},
                 {verjuengungsforschung, 1506},
                 {v_partei, 9472},
                 {pdh, 4262},
                 {abg, 4442},
                 {appd, 1929},
                 {die_basis, 13707},
                 {dkp, 2229},
                 {die_neue_mitte, 1369},
                 {volt, 27612},
                 {klimaliste, 6212}
                ],
    Rankings  = consensus:largest_remainder_rankings(Votes, 133, 0.05),
    rankings_test_helpers:assert_seats(
        Rankings, 133,
        #{cdu => 52, afd => 28, spd => 23, grn => 22, fdp => 8}),
    ?assertEqual(5, map_size(rankings_test_helpers:seats_by_name(Rankings))).

% https://en.wikipedia.org/wiki/2024_Brandenburg_state_election
% Brandenburg's Landtag has 88 seats allocated by Hare-Niemeyer among lists with
% at least 5% of valid second votes or one constituency seat. No party qualified
% by constituency seat alone and there were no overhang or leveling seats in
% 2024, so a statewide Hare-Niemeyer apportionment reproduces the official
% totals.
largest_remainder_2024_brandenburg_state_parliament_case() ->
    Votes     = [
                 {spd, 463800},
                 {afd, 438904},
                 {bsw, 202421},
                 {cdu, 181716},
                 {grn, 62057},
                 {lnk, 44706},
                 {bvb_fw, 38573},
                 {tierschutzpartei, 30041},
                 {plus, 13584},
                 {fdp, 12475},
                 {dlw, 6633},
                 {wu, 3878},
                 {iii_weg, 1810},
                 {dkp, 1021}
                ],
    Rankings  = consensus:largest_remainder_rankings(Votes, 88, 0.05),
    rankings_test_helpers:assert_seats(
        Rankings, 88,
        #{spd => 32, afd => 30, bsw => 14, cdu => 12}),
    ?assertEqual(4, map_size(rankings_test_helpers:seats_by_name(Rankings))).

% https://en.wikipedia.org/wiki/2024_Thuringian_state_election
% The Landtag has 88 seats allocated by Hare-Niemeyer among lists with at least
% 5% of valid second votes, and there were no overhang or leveling seats in
% 2024, so a statewide Hare-Niemeyer apportionment reproduces the official
% totals.
largest_remainder_2024_thuringian_state_parliament_case() ->
    Votes     = [
                 {afd, 396704},
                 {cdu, 285141},
                 {bsw, 190448},
                 {lnk, 157641},
                 {spd, 73088},
                 {grn, 38289},
                 {fw, 15371},
                 {fdp, 13582},
                 {apft, 12113},
                 {wu, 6780},
                 {familie, 5722},
                 {bd, 5508},
                 {piraten, 3718},
                 {oedp, 2389},
                 {mlpd, 1342}
                ],
    Rankings  = consensus:largest_remainder_rankings(Votes, 88, 0.05),
    rankings_test_helpers:assert_seats(
        Rankings, 88,
        #{afd => 32, cdu => 23, bsw => 15, lnk => 12, spd => 6}),
    ?assertEqual(5, map_size(rankings_test_helpers:seats_by_name(Rankings))).

% https://en.wikipedia.org/wiki/2026_Berlin_state_election
% Berlin's Abgeordnetenhaus has 130 base seats allocated by Hare-Niemeyer among
% lists with at least 5% of valid second votes; overhang and leveling seats grew
% it to 153 in 2026, and the final statewide Hare-Niemeyer apportionment
% reproduces the official totals.
largest_remainder_2026_berlin_state_parliament_case() ->
    Votes     = [
                 {lnk, 468391},
                 {cdu, 342746},
                 {afd, 296718},
                 {grn, 260896},
                 {spd, 221116},
                 {bsw, 86350},
                 {fdp, 46384},
                 {tierschutzpartei, 38678},
                 {volt, 37950},
                 {partei, 13349},
                 {pdf, 5700},
                 {oedp, 2560},
                 {dkp, 2051},
                 {du, 1518},
                 {sgp, 663},
                 {heimat, 521},
                 {b_stern, 81}
                ],
    Rankings  = consensus:largest_remainder_rankings(Votes, 153, 0.05),
    rankings_test_helpers:assert_seats(
        Rankings, 153,
        #{lnk => 45, cdu => 33, afd => 29, grn => 25, spd => 21}),
    ?assertEqual(5, map_size(rankings_test_helpers:seats_by_name(Rankings))).

% https://en.wikipedia.org/wiki/2026_Mecklenburg-Vorpommern_state_election
% The Landtag has 71 seats, with a 5% threshold of valid second votes and no
% overhang or leveling seats in 2026, so a statewide Hare-Niemeyer
% apportionment of the party-list votes reproduces the official totals.
largest_remainder_2026_mecklenburg_vorpommern_state_parliament_case() ->
    Votes     = [
                 {spd, 360396},
                 {afd, 388050},
                 {cdu, 49628},
                 {lnk, 66381},
                 {grn, 57577},
                 {fdp, 10419},
                 {tierschutzpartei, 11121},
                 {fw, 3827},
                 {partei, 2768},
                 {piraten, 1983},
                 {oedp, 967},
                 {buendnis_c, 821},
                 {bsw, 49129},
                 {handwerker, 4797},
                 {kpd, 815},
                 {pdf, 936},
                 {team_freiheit, 2551},
                 {volt, 1906},
                 {wld, 1251}
                ],
    Rankings  = consensus:largest_remainder_rankings(Votes, 71, 0.05),
    rankings_test_helpers:assert_seats(
        Rankings, 71,
        #{spd => 29, afd => 32, lnk => 5, grn => 5}),
    ?assertEqual(4, map_size(rankings_test_helpers:seats_by_name(Rankings))).

% https://en.wikipedia.org/wiki/2026_Saxony-Anhalt_state_election
% The Landtag has 83 seats, with a 5% threshold of valid second votes and no
% overhang seats in 2026, so a statewide Hare-Niemeyer apportionment of the
% party-list votes reproduces the official totals.
largest_remainder_2026_saxony_anhalt_state_parliament_case() ->
    Votes     = [
                 {afd, 576037},
                 {cdu, 226622},
                 {spd, 122303},
                 {grn, 117498},
                 {lnk, 112541},
                 {bsw, 69291},
                 {fdp, 33969},
                 {fw, 15430},
                 {tierschutzpartei, 14356},
                 {gartenpartei, 7482},
                 {tierschutzallianz, 7283},
                 {volt, 4339},
                 {partei, 3487},
                 {pdf, 2778},
                 {die_basis, 1899}
                ],
    Rankings  = consensus:largest_remainder_rankings(Votes, 83, 0.05),
    rankings_test_helpers:assert_seats(
        Rankings, 83,
        #{afd => 39, cdu => 15, spd => 8, grn => 8, lnk => 8, bsw => 5}),
    ?assertEqual(6, map_size(rankings_test_helpers:seats_by_name(Rankings))).

% https://en.wikipedia.org/wiki/Largest_remainder_method#Examples
% The 11-seat Hare-quota worked example; 8 seats come from the integer parts
% and 3 go to the largest fractional remainders (whites, reds, blues).
largest_remainder_wikipedia_eleven_seat_case() ->
    Votes    = [ {yellows, 47000}, {whites, 16000}, {reds, 15800},
                 {greens, 12000}, {blues, 6100}, {pinks, 3100} ],
    Rankings = consensus:largest_remainder_rankings(Votes, 11),
    assert_default_threshold(Votes, 11),
    ?assertEqual(
        [{yellows, 5, 5.17}, {whites, 2, 1.76}, {reds, 2, 1.73},
         {greens, 1, 1.32}, {blues, 1, 0.67}, {pinks, 0, 0.34}],
        Rankings).

largest_remainder_max_seats_case() ->
    Votes          = basic_votes(),
    MaxSeatsByName = #{a => 2},
    Rankings      = consensus:largest_remainder_rankings(Votes, 8, 0.0, MaxSeatsByName),
    rankings_test_helpers:assert_seats(
        Rankings, 8, #{a => 2, b => 3, c => 2, d => 1}),
    ?assertEqual(
        consensus:largest_remainder_rankings(Votes, 8, 0.0, #{}),
        consensus:largest_remainder_rankings(Votes, 8)).
