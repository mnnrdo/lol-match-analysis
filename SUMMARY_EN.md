# What changed over 723 League of Legends matches?

[Interactive page](https://mnnrdo.github.io/lol-match-analysis/) · [French report with figures](reports/lol_analysis_report.md) · [R analysis](analysis/lol_analysis.Rmd) · [Français](README.md)

I wanted to know whether I was improving or simply playing different kinds of matches. Over 21 months, I moved from a fast game mode to a mix of draft and ranked games. That shift changes how much gold players earn, how long matches last and how often I play each role.

## Five findings

- **The estimated increase in vision score shrinks when I account for the update date.** Across 338 Normal Draft games as Support, my mean vision score per minute rose from 1.29 to 1.84. Adjusting for account, the difference was +0.52 (95% CI +0.39 to +0.65). [Patch 26.1](https://www.leagueoflegends.com/en-us/news/game-updates/patch-26-1-notes/) made some wards worth more. With an indicator starting on 8 January 2026 (Paris time), the difference fell to +0.17 (−0.11 to +0.45), which is inconclusive. Other changes around that date could also contribute. The increase in wards placed per 30 minutes was +3.13 (+1.61 to +4.64) after adjusting for account and +4.42 (+1.42 to +7.42) with the update indicator added.
- **The opposing Support is my yardstick.** They play the same match under the same rules. Our scores were nearly identical in the first period. In the last one, I averaged 0.22 more vision points per minute (95% CI 0.07 to 0.36). After adjusting for account, the estimated increase in my lead was 0.18 (−0.03 to +0.39). The interval includes zero, so the change remains uncertain.
- **Pooling game modes reversed the gold comparison.** Median gold per minute was 6.45 lower in wins overall, yet 28.45 higher in draft and ranked games and 43.70 higher in Swiftplay. The higher-income mode accounted for 41% of losses and 35% of wins.
- **The loss-streak result was inconclusive.** From game three of a session onward, I won 34 of 68 games after at least two consecutive losses and 113 of 233 otherwise. The adjusted odds ratio was 1.135 (95% CI 0.685 to 1.880). Only sessions that continued could contribute a subsequent outcome.
- **I now finish the Support quest earlier.** The Support's starting item upgrades as it earns gold, until its quest is complete. In Normal Draft, my median completion time (Kaplan–Meier) went from 15:46 in the first period to 13:18 in the last, while the opposing Support stayed at about 13:50. The average gap moved by 2.4 minutes in my favour (95% CI 1.7 to 3.2), and by 2.3 minutes (1.4 to 3.2) after adjusting for champion and account. The data do not say why.

## How I checked the results

I used queue identifiers to remove 32 games against bots, then excluded 23 early endings and 5 ARAM games. This left 723 PvP matches from two accounts, grouped into 244 sessions and four periods. I used session-clustered standard errors for the main regressions and compared estimates across model specifications.

I trained a logistic classifier on the first 564 matches and evaluated it on the final 159. It ranked the win higher in about 86% of win–loss pairs (AUC 0.862, Brier score 0.151). It used end-of-game statistics, so this is a retrospective classification exercise. It cannot forecast a match before play starts.

The [interactive page](https://mnnrdo.github.io/lol-match-analysis/) is in French. It covers eleven questions, with a searchable view of the champions I face and the ones my team bans. The report covers champion comparisons, item choices and 3,428 geolocated events from 195 of 198 sampled Support timelines. These are associations from one player's history. I replaced account and match IDs with aliases and removed exact dates, times and ranking points. This does not eliminate the possibility of linking detailed records to external match histories.

Data and game assets are subject to [Riot Games’ terms](https://developer.riotgames.com/terms). See the [credits](README.md#sources-et-crédits).

lol-match-analysis isn't endorsed by Riot Games and doesn't reflect the views or opinions of Riot Games or anyone officially involved in producing or managing Riot Games properties. Riot Games, and all associated properties are trademarks or registered trademarks of Riot Games, Inc.
