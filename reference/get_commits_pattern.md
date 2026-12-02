# Get commits associated with a text pattern

Get commits associated with a text pattern

## Usage

``` r
get_commits_pattern(
  repo = ".",
  pattern = c(Ticket = "#[[:digit:]]+"),
  pattern.table = NULL,
  ref = "main",
  path = NULL,
  silent = FALSE
)
```

## Arguments

- repo:

  a path to a repository or a `git_repository` object. Default is '.'

- pattern:

  Named vector with regex pattern to expose commits, like
  `c("Issues" = "#\[\[:digit:\]\]")` for issues

- pattern.table:

  data.frame with two columns: pattern and description of the pattern.
  This is used as correspondence table to add some names to existing
  patterns.

- ref:

  The name of a reference to list commits from e.g. a tag or a branch.
  The default is NULL for the current branch.

- path:

  The path to a file. If not NULL, only commits modifying this file will
  be returned. Note that modifying commits that occurred before the file
  was given its present name are not returned; that is, the output of
  `git log` with `--no-follow` is reproduced.

- silent:

  Logical. Whether to hide messages.

## Value

A tibble with one line for each commit, duplicated if associated with
multiple patterns and the following columns:

- sha: sha of the commit

- summary: First line of the commit message

- message: Full content of the commit message

- author: author of the commit

- email: email of the author

- when: commit time

- order: order of commit messages. 1 is the oldest.

- tag.name: name of tag associated with all commits since the last tag

- tag.message: message of the tagged commit

- pattern.type: name of the pattern found in the commit message

- pattern.content: pattern found in the commit message

## Examples

``` r
repo <- fake_repo()
get_commits_pattern(repo = repo, pattern = c("Ticket" = "#[[:digit:]]+"))
#> 4 commits found.
#> # A tibble: 7 × 12
#>   sha            summary message author email when                order tag.name
#>   <chr>          <chr>   <chr>   <chr>  <chr> <dttm>              <int> <chr>   
#> 1 9e8a57a38a515… Add NE… "Add N… Alice  alic… 2026-12-02 20:07:22     4 NA      
#> 2 9e8a57a38a515… Add NE… "Add N… Alice  alic… 2026-12-02 20:07:22     4 NA      
#> 3 9e8a57a38a515… Add NE… "Add N… Alice  alic… 2026-12-02 20:07:22     4 NA      
#> 4 9f66678a45872… Third … "Third… Alice  alic… 2026-12-02 20:07:22     3 v0.1    
#> 5 9f66678a45872… Third … "Third… Alice  alic… 2026-12-02 20:07:22     3 v0.1    
#> 6 2f868bf0d4362… exampl… "examp… Alice  alic… 2026-12-02 20:07:22     2 v0.1    
#> 7 1df0ebfd9a5d6… First … "First… Alice  alic… 2026-12-02 20:07:22     1 v0.1    
#> # ℹ 4 more variables: tag.message <chr>, pattern.type <chr>,
#> #   pattern.content <chr>, pattern.title <chr>
get_commits_pattern(repo = repo,
  pattern = c("Ticket" = "ticket[[:digit:]]+", "Issues" = "#[[:digit:]]+"))
#> 4 commits found.
#> # A tibble: 12 × 12
#>    sha           summary message author email when                order tag.name
#>    <chr>         <chr>   <chr>   <chr>  <chr> <dttm>              <int> <chr>   
#>  1 9e8a57a38a51… Add NE… "Add N… Alice  alic… 2026-12-02 20:07:22     4 NA      
#>  2 9e8a57a38a51… Add NE… "Add N… Alice  alic… 2026-12-02 20:07:22     4 NA      
#>  3 9e8a57a38a51… Add NE… "Add N… Alice  alic… 2026-12-02 20:07:22     4 NA      
#>  4 9e8a57a38a51… Add NE… "Add N… Alice  alic… 2026-12-02 20:07:22     4 NA      
#>  5 9e8a57a38a51… Add NE… "Add N… Alice  alic… 2026-12-02 20:07:22     4 NA      
#>  6 9f66678a4587… Third … "Third… Alice  alic… 2026-12-02 20:07:22     3 v0.1    
#>  7 9f66678a4587… Third … "Third… Alice  alic… 2026-12-02 20:07:22     3 v0.1    
#>  8 9f66678a4587… Third … "Third… Alice  alic… 2026-12-02 20:07:22     3 v0.1    
#>  9 2f868bf0d436… exampl… "examp… Alice  alic… 2026-12-02 20:07:22     2 v0.1    
#> 10 2f868bf0d436… exampl… "examp… Alice  alic… 2026-12-02 20:07:22     2 v0.1    
#> 11 1df0ebfd9a5d… First … "First… Alice  alic… 2026-12-02 20:07:22     1 v0.1    
#> 12 1df0ebfd9a5d… First … "First… Alice  alic… 2026-12-02 20:07:22     1 v0.1    
#> # ℹ 4 more variables: tag.message <chr>, pattern.type <chr>,
#> #   pattern.content <chr>, pattern.title <chr>
```
