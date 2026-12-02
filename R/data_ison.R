# Classics ####

## Adolescents ####

#' One-mode subset of the adolescent society network (Coleman 1961)
#'
#' @description
#'  One-mode subset of Coleman's adolescent society network (Coleman 1961),
#'  as used in Feld's (1991) "Why your friends have more friends than you do".
#'  Coleman collected data on friendships among students in 12 U.S. high schools.
#'  Feld explored a subset of 8 girls from one of these schools, "Marketville",
#'  and gave them fictitious names, which are retained here.
#' @docType data
#' @keywords datasets
#' @name ison_adolescents
#' @usage data(ison_adolescents)
#' @references
#'   Coleman, James S. 1961. _The Adolescent Society_.
#'   New York: Free Press.
#'
#'   Feld, Scott. 1991. “Why your friends have more friends than you do”
#'   _American Journal of Sociology_ 96(6): 1464-1477.
#'   \doi{10.1086/229693}.
#' @format
#'   ```{r, echo = FALSE}
#'   ison_adolescents
#'   ```
"ison_adolescents"

## Algebra ####

#' Multiplex graph object of friends, social, and task ties (McFarland 2001)
#'
#' @description
#'  Multiplex graph object of friends, social, and task ties 
#'  between 16 anonymous students in an honors algebra class (M182).
#'  Each type of tie is weighted:
#'  the `friends` ties are weighted 
#'  `2` = best friends, `1` = friend, and `0` is not a friend;
#'  `social` consists of social interactions per hour;
#'  and `tasks` consists of task interactions per hour.
#' @docType data
#' @keywords datasets
#' @name ison_algebra
#' @usage data(ison_algebra)
#' @references
#' McFarland, Daniel A. (2001) “Student Resistance.”
#' _American Journal of Sociology_ 107(3): 612-78.
#' \doi{10.1086/338779}.
#' @source 
#' See also `data(studentnets.M182, package = "NetData")`
#' 
#' Larger comprehensive data set publicly available, contact Daniel A. McFarland for details.
#' @format
#'   ```{r, echo = FALSE}
#'   ison_algebra
#'   ```
"ison_algebra"

## Bank wiring room ####

#' One-mode multiplex, signed network of the bank wiring room (Roethlisberger and Dickson 1939)
#'
#' @description
#'   Observational data on 14 Western Electric employees in the bank wiring
#'   room of the Hawthorne plant, first reported by Roethlisberger and Dickson
#'   (1939) and better known through Homans' (1950) scrutiny of the
#'   interactions and the blockmodel analysis in Breiger, Boorman and Arabie
#'   (1975). The men worked in a single room, and their interaction was
#'   recorded by an observer stationed there over several months.
#'
#'   Six layers of tie were recorded, four positive and two negative.
#'   As is the convention for 'stocnet' objects, the sign of a tie is the sign
#'   of its `weight`:
#'
#'   - _friendship_ (`weight` > 0): positive ties of friendship
#'   - _games_ (`weight` > 0): participation in horseplay
#'   - _help_ (`weight` > 0): helping another with their work
#'   - _trades_ (`weight` > 0): trading job assignments, weighted by
#'   the number of times observed
#'   - _antagonism_ (`weight` < 0): antagonistic behaviour
#'   - _conflict_ (`weight` < 0): participation in arguments about open windows
#'
#'   One nodal attribute is included:
#'
#'   - _role_: one of `inspector` (I1, I3), `wireman` (W1 to W9),
#'   or `solderer` (S1, S2, S4)
#' @details
#'   The network is directed as a whole because the `help` and `trades`
#'   relations are asymmetric.
#'   The four symmetric relations are held once per dyad,
#'   and the info component records the directedness of each layer.
#'   Coercion to another class reciprocates those layers again,
#'   because an 'igraph' or 'network' object is directed or undirected as a
#'   whole. `to_layer()` returns an undirected network for a symmetric layer.
#'
#'   All ties are weighted `1` or `-1` except `trades`,
#'   which carries the observed count.
#' @docType data
#' @keywords datasets
#' @name ison_bankwiring
#' @references
#'   Roethlisberger, Fritz J., and William J. Dickson. 1939.
#'   _Management and the Worker_.
#'   Cambridge MA: Harvard University Press.
#'   \doi{10.4324/9780203503010}
#'
#'   Homans, George C. 1950.
#'   _The Human Group_.
#'   New York: Harcourt-Brace.
#'
#'   Breiger, Ronald L., Scott A. Boorman, and Phipps Arabie. 1975.
#'   "An algorithm for clustering relational data with applications to social
#'   network analysis and comparison with multidimensional scaling".
#'   _Journal of Mathematical Psychology_ 12(3): 328-383.
#'   \doi{10.1016/0022-2496(75)90028-0}
#' @source
#'   The UCINET standard dataset collection, as distributed in `{xUCINET}`.
#'   The DOI given for Roethlisberger and Dickson resolves to the 2004
#'   Routledge reissue; the 1939 original predates DOI registration.
#' @usage data(ison_bankwiring)
#' @format
#'   ```{r, echo = FALSE}
#'   ison_bankwiring
#'   ```
"ison_bankwiring"

## Centrality ####

#' One-mode and two-mode centrality demonstration networks
#'
#' This network should solely be used
#' for demonstration purposes as it does not describe a real network.
#' A different node is the most central by each of degree, closeness,
#' betweenness, and eigenvector centrality,
#' as in the graphs that Brandes and Hildenbrand (2014) discuss.
#' To convert into the two-mode version,
#' assign `ison_centrality |> rename_nodes(mode = twomode_type)`.
#' Before version 2.5.0, this network was called `ison_brandes`.
#' @section Deprecated:
#'   `ison_brandes` is deprecated on 2026-11-15.
#'   It is a copy of `ison_centrality` under its former name,
#'   and will be removed in version 2.6.0.
#'   Use `ison_centrality` instead.
#' @docType data
#' @keywords datasets
#' @name ison_centrality
#' @references
#'   Brandes, Ulrik, and Jan Hildenbrand. 2014.
#'   "Smallest graphs with distinct singleton centers".
#'   _Network Science_ 2(3): 416-418.
#'   \doi{10.1017/nws.2014.25}
#' @usage data(ison_centrality)
#' @format
#'   ```{r, echo = FALSE}
#'   ison_centrality
#'   ```
"ison_centrality"

#' @rdname ison_centrality
#' @format NULL
#' @usage data(ison_brandes)
"ison_brandes"

## Classmates ####

#' One-mode longitudinal network of Dutch classmates (Knecht 2008)
#'
#' @description
#'   Friendship among 26 pupils aged 11 to 13 in a Dutch school class,
#'   measured at four time points over one school year, collected by Andrea
#'   Knecht for her dissertation. The data are widely used to illustrate the
#'   joint dynamics of network selection and behavioural influence.
#'
#'   Two layers of tie are recorded:
#'
#'   - _friends_: friendship nominations, at each of the four waves
#'   - _primary_: whether the pupils knew each other from primary school.
#'   This is a time-invariant baseline relation and recorded at wave 1 only.
#'
#'   Five fixed nodal attributes are included:
#'
#'   - _sex_: `female` or `male`
#'   - _age_: age at wave 1, in years
#'   - _ethnicity_: `Dutch` or `non-Dutch`
#'   - _religion_: religion of the father, one of `Christian`, `none`, `other`
#'   - _advice_: the school advice for the level of secondary education,
#'   from 4 (low) to 8 (high)
#'
#'   Two further attributes change over the waves, and are held as nodal
#'   changes for waves 2 to 4:
#'
#'   - _delinquency_: self-reported delinquent behaviour,
#'   measured at all four waves
#'   - _alcohol_: self-reported alcohol use,
#'   not measured at wave 1 and so `NA` there
#' @details
#'   Missing attribute values, coded `-99` elsewhere, are recorded as `NA` here.
#'
#'   The source data also distinguish nominations that are missing (`9`) from
#'   those that are structurally missing (`10`), where the pupil was not in the
#'   class at that wave. The two are recorded differently here.
#'
#'   A missing nomination says that a pupil did not answer. One pupil did not
#'   answer at wave 2 and two did not at wave 3, which is logged as a change of
#'   their `na` status, and a change back at the wave they answer again.
#'   Every nomination they would have given is then missing: 25 at wave 2 and 48
#'   at wave 3, which `as_missinglist()` returns.
#'   The nominations they received are not missing, since the other pupils
#'   still answered. Recording them this way, rather than as the absence of a
#'   tie, keeps a nomination nobody gave from being read as one somebody
#'   withheld. `impute_ties()` treats them as absent ties, with
#'   `rule = "zero"`, or imputes them, with one of its other rules.
#'
#'   A structurally missing nomination says only that one pupil was not in the
#'   class, from wave 3 onwards. That pupil leaving is logged as a change of
#'   their `active` status at wave 3, which `as_siena()` renders as a
#'   composition change, and no ties are recorded for them at either wave.
#'   Nothing they might have been nominated for is missing at those waves
#'   either, since there was nothing there to miss. This is why the two pupils
#'   who did not answer at wave 3 have 24 missing nominations each and not 25.
#'
#'   Nobody was asked to nominate themselves, so the diagonal of each matrix is
#'   dropped. This drops a self-tie in each of the wave 2 friendship and
#'   primary-school matrices, and a self-nomination coded as missing in the
#'   wave 2 and wave 3 friendship matrices.
#' @docType data
#' @keywords datasets
#' @name ison_classmates
#' @references
#'   Knecht, Andrea. 2008.
#'   _Friendship Selection and Friends' Influence. Dynamics of Networks and
#'   Actor Attributes in Early Adolescence_.
#'   PhD dissertation, University of Utrecht.
#'
#'   Knecht, Andrea, Tom A. B. Snijders, Chris Baerveldt,
#'   Christian E. G. Steglich, and Werner Raub. 2010.
#'   "Friendship and Delinquency: Selection and Influence Processes in Early Adolescence".
#'   _Social Development_ 19(3): 494-514.
#'   \doi{10.1111/j.1467-9507.2009.00564.x}
#' @usage data(ison_classmates)
#' @format
#'   ```{r, echo = FALSE}
#'   ison_classmates
#'   ```
"ison_classmates"

## Dolphins ####

#' One-mode, undirected network of frequent associations in a dolphin pod (Lusseau et al. 2003)
#'
#' @description
#'   These data contain the frequent associations between the 62 dolphins of a
#'   community of bottlenose dolphins living in Doubtful Sound, New Zealand.
#'   The network was constructed from systematic boat surveys of the fjord
#'   over seven years, from November 1994 to November 2001.
#'   Each time a school of dolphins was encountered,
#'   its adult members were photographed and identified by the natural
#'   markings on their dorsal fins, which gave the composition of 1,292 schools.
#'   How closely two dolphins associated was measured by a half-weight index,
#'   and compared to the index expected when the members of the schools are
#'   permuted at random.
#'   A tie joins a pair of 'preferred companions':
#'   two dolphins that were seen in the same school
#'   more often than expected by chance.
#'   Lusseau (2003) reports 64 adult individuals;
#'   the 62 here are those of the network that Lusseau and Newman (2004)
#'   share, with the same 159 ties.
#'   Additional information can be found in the literature cited below.
#' @docType data
#' @keywords datasets
#' @name ison_dolphins
#' @references
#'   Lusseau, David, K. Schneider, O. J. Boisseau, P. Haase, E. Slooten, and S. M. Dawson. 2003. 
#'   "The bottlenose dolphin community of Doubtful Sound features a large proportion of long-lasting associations", 
#'   _Behavioral Ecology and Sociobiology_ 54, 396-405.
#'   
#'   Lusseau, David. 2003.
#'   "The emergent properties of a dolphin social network",
#'   _Proc. R. Soc. London B_ 270(S): S186-S188.
#'   \doi{10.1098/rsbl.2003.0057}
#'   
#'   Lusseau, David, and Mark E. J. Newman. 2004.
#'   "Identifying the role that animals play in their social networks".
#'   _Proc. R. Soc. London B_ 271(S6).
#'   \doi{10.1098/rsbl.2004.0225}
#'   Lusseau, David. 2007. 
#'   "Evidence for social role in a dolphin social network". 
#'   _Evolutionary Ecology_ 21: 357–366. 
#'   \doi{10.1007/s10682-006-9105-0}
#' @usage data(ison_dolphins)
#' @format 
#'   ```{r, echo = FALSE}
#'   ison_dolphins
#'   ```
"ison_dolphins"

## Emotions ####

#' One-mode, weighted network of emotional transitions (Trampe et al. 2015)
#'
#' @description
#'   Emotions are highly interconnected, and one emotion often follows another.
#'   This network describes the transitions between 18 different emotions as 
#'   experienced in everyday life.
#'   The data is collected from more than 11,000 participants,
#'   who used a francophone smartphone application to complete short
#'   questionnaires on the emotions they felt at a given moment.
#'   They were asked about nine positive emotions
#'   (alertness, amusement, awe, gratitude, hope, joy, love, pride, and
#'   satisfaction) and nine negative emotions.
#'   While Trampe et al. (2015) created and analysed an undirected network 
#'   in their paper, the directed network constructed by Will Hipson 
#'   is shared here.
#' @docType data
#' @keywords datasets
#' @name ison_emotions
#' @references
#'   Trampe, Debra, Jordi Quoidbach, and Maxime Taquet. 2015. 
#'   "Emotions in everyday life". 
#'   _PLOS ONE_. 
#'   \doi{10.1371/journal.pone.0145450}
#'   
#'   Hipson, Will. 2019.
#'   https://www.r-bloggers.com/2019/03/network-analysis-of-emotions/
#' @usage data(ison_emotions)
#' @format 
#'   ```{r, echo = FALSE}
#'   ison_emotions
#'   ```
"ison_emotions"

## Florentine families ####

#' One-mode multiplex network of Florentine families (Padgett and Ansell 1993)
#'
#' @description
#'   Marriage alliances and business dealings among 16 Renaissance Florentine
#'   families, coded by John Padgett from historical documents and analysed by
#'   Padgett and Ansell (1993) as an account of how the Medici came to control
#'   the city around 1430. Two factions dominated that struggle, one around the
#'   Medici and one around the Strozzi.
#'
#'   Two layers of tie are recorded:
#'
#'   - _business_: recorded financial ties such as loans, credits,
#'   and joint partnerships
#'   - _marriage_: marriage alliances between the families
#'
#'   Three nodal attributes are included:
#'
#'   - _wealth_: each family's net wealth in 1427, in thousands of lira
#'   - _priorates_: the number of seats on the civic council held between
#'   1282 and 1344
#'   - _totalties_: the number of business or marriage ties the family has in
#'   the larger dataset of 116 families used by Breiger and Pattison (1986)
#' @details
#'   Both relations are recorded symmetrically here, as in the original coding.
#'   As Breiger & Pattison (1986) point out, this is defensible for marriage ties
#'   but unfortunate for the financial ties, which were almost certainly directed.
#'   Because both layers are symmetric, each tie is stored once per dyad rather
#'   than as a pair of reciprocated arcs.
#'   The Pucci family is an isolate in both relations.
#' @docType data
#' @keywords datasets
#' @name ison_florentine
#' @references
#'   Padgett, John F., and Christopher K. Ansell. 1993.
#'   "Robust Action and the Rise of the Medici, 1400-1434".
#'   _American Journal of Sociology_ 98(6): 1259-1319.
#'   \doi{10.1086/230190}
#'   
#'   Breiger, Ron, and Philippa Pattison. 1986. 
#'   "Cumulated social roles: The duality of persons and their algebras." 
#'   _Social Networks_, 8: 215-256.
#'   \doi{10.1016/0378-8733(86)90006-7}
#' @usage data(ison_florentine)
#' @format
#'   ```{r, echo = FALSE}
#'   ison_florentine
#'   ```
"ison_florentine"

## Fraternity ####

#' One-mode longitudinal network of fraternity preferences (Newcomb 1961)
#'
#' @description
#'   Weekly sociometric preference rankings among 17 men attending the
#'   University of Michigan in the autumn of 1956. The men were recruited to
#'   live in off-campus fraternity housing rented for them as part of the
#'   Michigan Group Study Project, supervised by Theodore Newcomb from 1953 to
#'   1956. All were incoming transfer students with no prior acquaintance of
#'   one another, which makes this one of the earliest records of a social
#'   structure forming from scratch.
#'
#'   Each week, every man ranked all 16 others from most to least preferred.
#'   No ties in rank were allowed; each wave is a complete directed network.
#'   Two tie attributes record this:
#'
#'   - _rank_: the raw ranking given, where `1` is the respondent's
#'   first preference and `16` their last
#'   - _weight_: the ranking reversed (`17 - rank`), so that larger values
#'   indicate stronger preference, as expected by weighted measures
#' @details
#'   The men are anonymised as `A01` to `A17`.
#'   Waves are numbered by the week of observation. Data were collected in
#'   weeks 1 to 9 and 11 to 16; no data were collected in week 10.
#'   The network therefore has 15 waves but a maximum wave number of 16.
#' @docType data
#' @keywords datasets
#' @name ison_fraternity
#' @references
#'   Newcomb, Theodore M. 1961.
#'   _The Acquaintance Process_.
#'   New York: Holt, Rinehart and Winston.
#'   \doi{10.1037/13156-000}
#'
#'   Nordlie, Peter. 1958.
#'   _A longitudinal study of interpersonal attraction in a natural group setting_.
#'   Unpublished doctoral dissertation, University of Michigan.
#'
#'   White, Harrison C., Scott A. Boorman, and Ronald L. Breiger. 1976.
#'   "Social Structure from Multiple Networks. I. Blockmodels of Roles and Positions".
#'   _American Journal of Sociology_ 81(4): 730-780.
#'   \doi{10.1086/226141}
#' @usage data(ison_fraternity)
#' @format
#'   ```{r, echo = FALSE}
#'   ison_fraternity
#'   ```
"ison_fraternity"

## High-tech ####

#' One-mode multiplex, directed network of managers of a high-tech company (Krackhardt 1987)
#'
#' @description
#'   21 managers of a company of just over 100 employees manufactured high-tech equipment 
#'   on the west coast of the United States.
#'   Three types of ties were collected:
#'   
#'   - _advice_: every manager's answers to the question
#'   "Who would this person go to for help or advice at work?",
#'   asked about each of the 21 managers in turn
#'   - _friends_: every manager's answers to the question
#'   "Who would this person consider to be a friend?",
#'   again asked about each of the 21 managers
#'   - _reports_: "To whom do you report?" based on company reports
#'   
#'   The advice and friendship layers are therefore cognitive social
#'   structures: each manager reports on every tie among all 21 managers,
#'   and each tie names the manager who reported it in its 'by' column.
#'   The reports layer is taken from company records, so its ties name no
#'   reporter.
#'   
#'   The data is anonymised, but four nodal attributes are included:
#'   
#'   - _age_: the manager's age in years
#'   - _tenure_: the manager's length of service
#'   - _level_: the manager's level in the corporate hierarchy,
#'   where 3 = CEO, 2 = Vice President, and 1 = manager
#'   - _dept_: one of four departments, B, C, D, E,
#'   with the CEO alone in A
#' @details
#'   Most measures pool every report as a tie of its own, so a tie reported
#'   by all 21 managers counts 21 times.
#'   Use `to_reporter()` for one manager's view of the network,
#'   or `to_aggregated(over = "by")` to combine the views.
#'   Each manager's own report on their own ties,
#'   `to_aggregated(ison_hightech, over = "by", reporters = "sender")`,
#'   gives the network that earlier versions of this dataset held,
#'   and that is often distributed as the high-tech managers network.
#'   
#'   The friendship reports come from `cssTools::highTechManagers`
#'   (Yenigun, Ertan, and Siciliano 2016).
#'   That dataset replaces manager 17's report on their own friendships,
#'   which it describes as naming every other manager,
#'   with the reports of the other managers about manager 17.
#'   Here that row is instead taken from the friendship network of the earlier
#'   versions, in which manager 17 names 18 of the other 20 managers.
#'   The advice reports come from the transcription of the appendix of
#'   Krackhardt (1987) by Izabel Aguiar.
#' @source
#'   Aguiar, Izabel. 2022. "Krackhardt's Cognitive Social Structures".
#'   \url{https://github.com/izabelaguiar/krackhardt}
#'   
#'   Yenigun, Deniz, Gunes Ertan, and Michael Siciliano. 2016.
#'   _cssTools: Cognitive Social Structure Tools_. R package version 1.0.
#'   \doi{10.32614/CRAN.package.cssTools}
#' @docType data
#' @keywords datasets
#' @name ison_hightech
#' @usage data(ison_hightech)
#' @references
#'   Krackhardt, David. 1987. "Cognitive social structures". _Social Networks_ 9(2): 109-134.
#'   \doi{10.1016/0378-8733(87)90009-8}
#' @format
#'   ```{r, echo = FALSE}
#'   ison_hightech
#'   ```
"ison_hightech"

## Judo moves ####

#' One-mode judo moves network (Bastazini 2025)
#'
#' @description
#'   Judo is a martial art with a long history and many different techniques.
#'   It involves a dynamic 'chess match' of throws, holds, locks, 
#'   submission techniques, and other maneuvers.
#'   The techniques are often combined in sequences to create fluid and 
#'   effective combinations to score points or achieve victory.
#'   As the author of this network describes,
#'   "While individual techniques (called waza) are foundational,
#'   the real artistry lies in how they are chained together --
#'   through renraku-waza (combination techniques) and 
#'   renzoku-waza (continuous combination techniques)"
#'   This network describes the relationships between 33 individual judo moves,
#'   as recognised by the Kodokan (the official international governing body of judo),
#'   where an arc indicates that one move can be followed by another.
#' @docType data
#' @keywords datasets
#' @name ison_judo_moves
#' @usage data(ison_judo_moves)
#' @references
#'   Bastazini, Vinicius. 2025. 
#'   "The Dynamics of the “Gentle Way”: Exploring Judo Attack Combinations as Networks in R",
#'   https://geekcologist.wordpress.com/2025/05/27/the-dynamics-of-the-gentle-way-exploring-judo-attack-combinations-as-networks-in-r/
#'   
#'   Kashiwazaki, Katsuhiko, and Hidetoshi Nakanishi. 1995. 
#'   _Attacking Judo: A Guide to Combinations and Counters_. 
#'   Ippon Books.
#'   
#'   Kawaishi, Mikinosuke. 1963. 
#'   _Standing judo: The combinations and counter-attacks_. 
#'   Budoworks.
#'   
#'   van Haesendonck, F.M. 1968. 
#'   _Judo: Ecyclopédie par l’Image_. 
#'   Éditions Erasme: Anvers-Bruxelles.
#' @format
#'   ```{r, echo = FALSE}
#'   ison_judo_moves
#'   ```
"ison_judo_moves"

## Karateka ####

#' One-mode karateka network (Zachary 1977)
#'
#' @description
#'   The network was observed in a university karate club over three years,
#'   from 1970 to 1972, and published in 1977.
#'   The network describes association patterns among 34 members
#'   and maps out allegiance patterns between members and either Mr. Hi,
#'   the instructor, or John A., the club president,
#'   after an argument about hiking the price for lessons.
#'   The club had near 60 members at the time.
#'   The 34 in the network are those who met other members outside the club's
#'   classes and meetings, and the 'weight' of a tie is the number of contexts
#'   outside the club in which the two members met.
#'   The allegiance of each node is listed in the 'allegiance' node attribute,
#'   which takes the value 1 if the individual sided with Mr. Hi after the fight
#'   and 2 if the individual sided with John A.
#' @docType data
#' @keywords datasets
#' @name ison_karateka
#' @usage data(ison_karateka)
#' @references
#'   Zachary, Wayne W. 1977. “An Information Flow Model for Conflict and Fission in Small Groups.”
#'   _Journal of Anthropological Research_ 33(4):452–73.
#'   \doi{10.1086/jar.33.4.3629752}.
#' @format
#'   ```{r, echo = FALSE}
#'   ison_karateka
#'   ```
"ison_karateka"

## Koenigsberg ####

#' One-mode Seven Bridges of Koenigsberg network (Euler 1741)
#'
#' @description
#'   The Seven Bridges of Koenigsberg is a notable historical problem in mathematics and laid the foundations of graph theory. 
#'   The city of Koenigsberg in Prussia (now Kaliningrad, Russia) was set on both sides of the Pregel River, 
#'   and included two large islands which were connected to each other and the mainland by seven bridges.
#'   A weekend diversion for inhabitants was to find a walk through the city that would cross each bridge once and only once. 
#'   The islands could not be reached by any route other than the bridges, 
#'   and every bridge must have been crossed completely every time 
#'   (one could not walk half way onto the bridge and then turn around and later cross the other half from the other side).
#'   In 1735, Leonard Euler proved that the problem has no solution.
#'   
#'   Two pairs of the seven bridges run parallel, joining the same two
#'   landmasses: the Kraemer and Schmiede bridges join the Altstadt to the
#'   Kneiphof, and the Gruene and Koettel bridges join the Kneiphof to the
#'   Vorstadt. These parallel bridges are the problem and not an artefact of
#'   the data, so `tie_is_parallel()` marks four of the seven ties, and
#'   `as_matrix()` reports two rather than one in those cells.
#'   Each tie is named for the bridge it stands for in a 'name' column.
#' @docType data
#' @keywords datasets
#' @name ison_koenigsberg
#' @usage data(ison_koenigsberg)
#' @references
#'   Euler, Leonard. 1741. “Solutio problematis ad geometriam situs pertinentis.”
#'   _Commentarii academiae scientiarum Petropolitanae_.
#' @source `{igraphdata}`.
#'   Euler presented the solution to the St Petersburg Academy on
#'   26 August 1735; it was published in 1741 and is catalogued as
#'   Eneström 53.
#' @format
#'   ```{r, echo = FALSE}
#'   ison_koenigsberg
#'   ```
"ison_koenigsberg"

## Lawfirm ####

#' Multiplex, directed network of advice, friendship, and coworking in a law firm (Lazega 2001)
#'
#' @description
#'   These data contain the advice, friendship, and coworker ties among
#'   the 71 attorneys of a corporate law firm in New England:
#'   36 partners and 35 associates in the firm's offices in
#'   Boston, Hartford, and Providence.
#'   Lazega interviewed every attorney in the firm, and collected the data in 1991.
#'   Each attorney was given the list of all the firm's members,
#'   and named those they went to for basic professional advice,
#'   those they counted as friends, and those they worked with.
#'   A tie runs from the attorney who named another to the attorney named,
#'   so each of the three layers is directed.
#'
#'   Nodal attributes include the attorney's formal status (partner or associate),
#'   gender, office, seniority (years with the firm), age,
#'   type of practice (litigation or corporate), and the law school they attended.
#' @details
#'   The larger study from which these data come also measured individual
#'   performance (hours worked, fees brought in)
#'   and attitudes to various management policy options (see also `{sand}`),
#'   and an indirect control network.
#'   Many examples use only the 36 partners,
#'   which `to_subgraph(ison_lawfirm, status == "partner")` gives.
#' @docType data
#' @keywords datasets
#' @name ison_lawfirm
#' @usage data(ison_lawfirm)
#' @source `{networkdata}`
#' @references
#'   Lazega, Emmanuel. 2001.
#'   \emph{The Collegial Phenomenon: The Social Mechanisms of Cooperation Among Peers in a Corporate Law Partnership}.
#'   Oxford: Oxford University Press.
#'   \doi{10.1093/acprof:oso/9780199242726.001.0001}
#' @format
#'   ```{r, echo = FALSE}
#'   ison_lawfirm
#'   ```
"ison_lawfirm"

## Monks ####

#' Multiplex network of three one-mode signed, weighted networks and a three-wave longitudinal network of monks (Sampson 1969)
#'
#' @description
#'   The data were collected for an ethnographic study of community structure in a New England monastery. 
#'   Various sociometric data was collected of the novices attending the minor seminary of 'Cloisterville' 
#'   preparing to join the monastic order.
#'   
#'   - `type = "like"` records whom novices said they liked most at three time points/waves
#'   - `type = "esteem"` records whom novices said they held in esteem (weight > 0) and disesteem (weight < 0)
#'   - `type = "praise"` records whom novices said they praised (weight > 0) and blamed (weight < 0)
#'   - `type = "influence"` records whom novices said were a positive influence (weight > 0) and negative influence (weight < 0)
#'   
#'   All networks are weighted.
#'   Novices' first choices are weighted 3, the second 2, and third choices 1.
#'   Some subjects offered tied ranks for their top four choices.
#'   The sign of each tie is held as the sign of its weight,
#'   so that the weights run from -3 to 3
#'   and neither the valence nor the rank is lost when the network is
#'   coerced to another class.
#'   
#'   In addition to node names,
#'   a 'groups' variable records the four groups that Sampson observed during his time there:
#'   
#'   - The _Loyal_ Opposition consists of novices who entered the monastery first and defended existing practices
#'   - The _Young Turks_ arrived later during a period of change and questioned practices in the monastery
#'   - The _Interstitial_ did not take sides in the debate
#'   - The _Outcasts_ were novices that were not accepted in the group
#'   
#'   Information about senior monks was not included.

#'   While `type = "like"` is observed over three waves,
#'   the rest of the data was recorded retrospectively from the end of the study,
#'   after the network fragmented.
#'   The waves in which the novitiates were expelled (1), voluntarily departed (2 and 3),
#'   or remained (4) are given in the nodal attribute "left".
#' @docType data
#' @keywords datasets
#' @name ison_monks
#' @references
#'   Sampson, Samuel F. 1969. _Crisis in a cloister_. 
#'   Unpublished doctoral dissertation, Cornell University.
#'   
#'   Breiger R., Boorman S. and Arabie P. 1975. 
#'   "An algorithm for clustering relational data with applications to social network analysis and comparison with multidimensional scaling". 
#'   _Journal of Mathematical Psychology_, 12: 328-383.
#' @usage data(ison_monks)
#' @format 
#'   ```{r, echo = FALSE}
#'   ison_monks
#'   ```
"ison_monks"

## Networkers ####

#' One-mode EIES dataset (Freeman and Freeman 1979)
#'
#' @description A directed, simple, named, weighted graph with 32 nodes and 440
#' edges. Nodes are academics and edges illustrate the communication patterns
#' on an Electronic Information Exchange System among them.
#' The 32 nodes are the participants who completed the study,
#' which asked about their acquaintances in January and September 1978.
#' Node attributes include the number of citations (`Citations`) and the discipline of the
#' researchers (`Discipline`). Edge weights illustrate the number of emails
#' sent from one academic to another over the studied time period.
#' @docType data
#' @keywords datasets
#' @name ison_networkers
#' @usage data(ison_networkers)
#' @source networkdata package
#' @references
#' Freeman, Sue C. and Linton C. Freeman. 1979.
#' \emph{The networkers network: A study of the impact of a new communications medium on sociometric structure}.
#' Social Science Research Reports No 46. Irvine CA, University of California.
#'
#' Wasserman Stanley and Katherine Faust. 1994.
#' \emph{Social Network Analysis: Methods and Applications}.
#' Cambridge University Press, Cambridge.
#' @format
#'   ```{r, echo = FALSE}
#'   ison_networkers
#'   ```
"ison_networkers"

## Physicians ####

#' Multiplex one-mode physician diffusion data (Coleman, Katz, and Menzel, 1966)
#'
#' @description
#'   Ron Burt prepared this data from 
#'   Coleman, Katz and Menzel's 1966 study on medical innovation. 
#'   They had collected data from physicians in four towns in Illinois: 
#'   Peoria, Bloomington, Quincy and Galesburg.
#'   The four cities are held in one network, with each physician's `city`
#'   as a node attribute.
#'   No physician is in two cities, so there are no ties between cities.
#'   `to_subgraphs(ison_physicians, "city")` returns the four networks.
#'   Before version 2.5.0, this dataset was a list of the four networks.
#'   
#'   Coleman, Katz and Menzel were concerned with the impact of network ties 
#'   on the physicians' adoption of a new drug, tetracycline. 
#'   Data on three types of ties were collected in response to three questions:
#'   
#'   - advice: "When you need information or advice about questions of therapy 
#'   where do you usually turn?" 
#'   - discussion: "And who are the three or four physicians with whom you most often find yourself 
#'   discussing cases or therapy in the course of an ordinary week – last week for instance?" 
#'   - friendship: "Would you tell me the first names of your three friends 
#'   whom you see most often socially?"
#'   
#'   Additional questions and records of prescriptions provided additional information: 
#'   - recorded date of tetracycline `adoption` date
#'   - years in `practice` 
#'   (note that these are `{messydates}`-compatible dates)
#'   - `conferences` attended 
#'   (those that attended "Specialty" conferences presumably also attended "General" conferences)
#'   - regular subscriptions to medical `journals`
#'   - `freetime` spent associating with doctors
#'   - `discussions`, discussions on medical matters when with other doctors socially
#'   - `clubs`, memberships in clubs with other doctors
#'   - `friends`, the number of top 3 friends that are doctors
#'   - time practicing in current `community`
#'   - `patients` load (ordinal)
#'   - `proximity`, the physical proximity to other physicians (in building/sharing office)
#'   - medical `specialty` (GP/Internist/Pediatrician/Other)
#'   - the `city` where the physician practised
#'
#'   The physicians were interviewed with structured interviews
#'   15 months after the drug was released.
#'   The month of adoption comes from the prescription records of
#'   the local pharmacies, not from the interviews.
#' @docType data
#' @keywords datasets
#' @name ison_physicians
#' @usage data(ison_physicians)
#' @references
#'   Coleman, James, Elihu Katz, and Herbert Menzel. 1966.
#'   \emph{Medical innovation: A diffusion study}.
#'   Indianapolis: The Bobbs-Merrill Company.
#'
#'   Coleman, James, Elihu Katz, and Herbert Menzel. 1957.
#'   "The diffusion of an innovation among physicians".
#'   _Sociometry_ 20(4): 253-270.
#'   \doi{10.2307/2785979}
#' @source `{networkdata}`
#' @format
#'   ```{r, echo = FALSE}
#'   ison_physicians
#'   ```
"ison_physicians"

## Southern Women ####

#' Two-mode southern women (Davis, Gardner and Gardner 1941)
#'
#' @description
#'   Two-mode network dataset collected by Davis, Gardner and Gardner (1941)
#'   about the pattern of a group of women's participation 
#'   at informal social events in Old City during a 9 month period,
#'   as reported in the \emph{Old City Herald} in 1936.
#'   By convention, the nodes are named by the women's first names 
#'   and the code numbers of the events,
#'   but the women's surnames and titles (Miss, Mrs.) are recorded here too.
#'   The events' dates are recorded in place of the Surname.
#'   A date describes the event and not the attendance,
#'   so each event enters the network on the date it is held,
#'   which the changes component records.
#'   `is_changing()` therefore marks this network TRUE,
#'   and `to_time()` returns the events held up to a given moment,
#'   without the women who attended no event by then.
#' @docType data
#' @keywords datasets
#' @name ison_southern_women
#' @usage data(ison_southern_women)
#' @references
#'   Davis, Allison, Burleigh B. Gardner, and Mary R. Gardner. 1941.
#'   \emph{Deep South}.
#'   Chicago: University of Chicago Press.
#' @format
#'   ```{r, echo = FALSE}
#'   ison_southern_women
#'   ```
"ison_southern_women"

## Tailor shop ####

#' One-mode multiplex, longitudinal network of a Zambian tailor shop (Kapferer 1972)
#'
#' @description
#'   Bruce Kapferer observed interactions in a tailor shop in Zambia, then
#'   Northern Rhodesia, over a period of ten months. His interest was in the
#'   changing patterns of alliance among the 39 workers during extended
#'   negotiations for higher wages.
#'
#'   Two layers of tie were recorded, each at two times seven months apart:
#'
#'   - _instrumental_: work- and assistance-related interactions
#'   - _sociational_: friendship and other socioemotional interactions
#'
#'   The data are of particular interest because an abortive strike occurred
#'   after the first set of observations, and a successful strike took place
#'   after the second, so the two waves bracket a change in the workers'
#'   collective capacity.
#' @details
#'   Worker names have been title-cased.
#'   While the network as a whole is listed as directed,
#'   only the `instrumental` layer is directed. 
#'   The `sociational` layer is symmetric.
#'   The info component records the directedness of each layer.
#'   Coercion to another class reciprocates that layer again,
#'   because 'igraph' or 'network' objects can only be directed or undirected. 
#' @docType data
#' @keywords datasets
#' @name ison_tailorshop
#' @references
#'   Kapferer, Bruce. 1972.
#'   _Strategy and Transaction in an African Factory_.
#'   Manchester: Manchester University Press.
#'
#'   Dosdall, Henrik. 2019.
#'   "Kapferer (1972): Strategy and Transaction in an African Factory".
#'   In _Schlüsselwerke der Netzwerkforschung_, 249-252. Wiesbaden: Springer.
#'   \doi{10.1007/978-3-658-21742-6_66}
#' @usage data(ison_tailorshop)
#' @format
#'   ```{r, echo = FALSE}
#'   ison_tailorshop
#'   ```
"ison_tailorshop"


