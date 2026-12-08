# Plot Triggering Time of Milestones in Simulated Trials

Plot Triggering Time of Milestones in Simulated Trials

## Usage

``` r
# S3 method for class 'milestone_time_summary'
plot(x, ...)
```

## Arguments

- x:

  an object returned by
  [`summarizeMilestoneTime()`](https://zhangh12.github.io/TrialSimulator/reference/summarizeMilestoneTime.md).

- ...:

  currently not supported.

## Value

no return value, called to display a boxplot of milestone triggering
times. Replicates in which a milestone is not triggered are excluded for
that milestone, and the percentage of replicates in which it is
triggered is shown in its label if lower than 100%. Long labels are
wrapped at spaces.
