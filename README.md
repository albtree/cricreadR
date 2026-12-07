# cricreadR
<img src="https://github.com/albtree/cricreadR/assets/88771954/9d320f4f-79ca-4045-89d7-38abb083a931" width="250" height="250">


A package of functions to read in Women's and Men's T20 and The Hundred cricket ball by ball data, and player statistics. Data has Impact models applied. Prior to 2026 data also has Win Probability and Expected Run models applied.

Competitions currently updating daily:
- Men's & Women's Big Bash League
- Men's & Women's Indian Premier League
- Major League Cricket
- Men's & Women's The Hundred
- Men's & Women's T20 World Cups

Some other Competitions have historical data - see: `competition_codes()` for more details.

To install package from github use one of the following code snippets:
```
# install.packages("remotes")
remotes::install_github("albtree/cricreadr")
```
```
# install.packages("pak")
pak::pak("albtree/cricreadR")
```

# Usage
The main usage of `cricreadR` is to load data directly from the repository - either in ball by ball format, or player statistics summarised by either games in a competition, or by the full competition. If a competition goes across two calendar years e.g. 2023/2024, then the earlier year is used as the official season. 
```
load_bbb_data(comp_code = "WBBL", season = 2023) 
# Returns Women's Big Bash League ball by ball data for the 2023 season.
load_player_competition_stats(comp_code = "IPL", season = 2023, team = "Sunrisers Hyderabad") 
# Returns player level competition level statistics for the Sunrisers Hyderabad team for the 2023 Indian Premier League season
load_player_game_stats(comp_code = "WSS", cricinfo_id = 803971) 
# Returns player level statistics for all games by the player represented by cricinfo_id 803971 (Amelia Kerr) in the Women's Super Smash League
competition_codes() 
# Returns a dataframe of all the competitions and seasons available in the data repository
load_team_logos()
# Returns a datafarme of team logos and colour codes
load_player_headshots()
# Returns a dataframe of player headshot URLs
```
