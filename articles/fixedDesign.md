# An Example of Fixed Design with Two Correlated Endpoints

In this vignette, we illustrate how to use `TrialSimulator` to simulate
a trial of two correlated endpoints. Under a fixed design, only one
milestone is specified for final analysis.

## Simulation Settings

- Trial consists of two active arms of high and low dose, and a
  standard-of-care arm.

- Patients are randomized into the trial with ratio `1:1:1`.

- 30 patients are randomized per month for the first 10 months, and 50
  patients per month after then until 1000 patients.

- Dropout rate is 10% at month 18, which is modeled by an exponential
  distribution, with rate parameter `-log(1 - 0.1)/18`.

- Modeled by a three-state illness-death model, two endpoints `PFS` and
  `OS` are simulated.

  - Primary endpoint `OS` has a medians of 15, 18.5, 20 months in
    standard-of-care, low dose and high dose arms, respectively.
  - Key secondary endpoint `PFS` has a median of 7, 9, 10 months in the
    three arms.
  - Pearson’s correlation between `OS` and `PFS` are 0.68, 0.65, and
    0.60 in the three arms.

- To ensures sufficient powers for both endpoints, final analysis is set
  when we have at least a total of 800 `PFS` events in the
  standard-of-care and high dose arm, meanwhile a total of 550 `OS`
  events are observed in three arms

  - `OS` is tested using one-sided logrank test.
  - `PFS` is tested using one-sided p-value from the Cox proportional
    hazard model as the PH assumption is assumed.
  - The Bonferroni correction is adopted to split overall
    $`\alpha = 5\%`$, i.e., claiming significant effect for an endpoint
    when p-value is lower than $`0.05/4`$.

## Transition Hazards of `PFS` and `OS`

We adopt the illness-death model to simulate the two endpoints. This
ensures `PFS` $`\leq`$`OS` with probability one, and makes no assumption
on latent variables or copula parameters. `TrialSimulator` offers a
function
[`solveThreeStateModel()`](https://zhangh12.github.io/TrialSimulator/reference/solveThreeStateModel.md)
to convert endpoints’ medians and correlation to the transition hazards,
which are required by the built-in generator
[`CorrelatedPfsAndOs3()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs3.md).
Refer to the vignette [Simulate Correlated Progression-Free Survival and
Overall Survival as Endpoints Under Illness-Death
Model](https://zhangh12.github.io/TrialSimulator/articles/simulatePfsAndOsIdm.md).
Note that data generated under the illness-death model may induce a
time-varying OS hazard ratio between treatment arms, violating the
proportional hazards (PH) assumption in a Cox model. For a data model
that is more suitable for PH Cox analysis, refer to the built-in
generator
[`CorrelatedPfsAndOs2()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs2.md)
and vignette of the [Gumbel copula
method](https://zhangh12.github.io/TrialSimulator/articles/simulatePfsAndOsGumbel.md).

``` r

pars_soc <- solveThreeStateModel(median_pfs = 7, median_os = 15, corr = .68, 
                                 h12 = seq(.07, .10, length.out = 50))
pars_soc
#>   corr        h01       h02        h12        error
#> 1 0.68 0.07498342 0.0240376 0.08959184 0.0001363832
```

``` r

pars_low <- solveThreeStateModel(median_pfs = 9, median_os = 18.5, corr = .65, 
                                 h12 = seq(.04, .07, length.out = 50))
pars_low
#>   corr        h01        h02        h12       error
#> 1 0.65 0.05059501 0.02642134 0.06204082 0.001646964
```

``` r

pars_high <- solveThreeStateModel(median_pfs = 10, median_os = 20, corr = .60, 
                                  h12 = seq(.02, .06, length.out = 50))
pars_high
#>   corr        h01        h02        h12      error
#> 1  0.6 0.03964373 0.02967099 0.04693878 0.00208503
```

| arm  |   h01 |   h02 |   h12 |
|:-----|------:|------:|------:|
| soc  | 0.075 | 0.024 | 0.090 |
| low  | 0.051 | 0.026 | 0.062 |
| high | 0.040 | 0.030 | 0.047 |

Transition hazards in three treatment arms {.table}

## Define Treatment Arms

We use generator
[`CorrelatedPfsAndOs3()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs3.md)
with
[`endpoint()`](https://zhangh12.github.io/TrialSimulator/reference/endpoint.md)
and
[`arm()`](https://zhangh12.github.io/TrialSimulator/reference/arm.md) to
define the three treatment arms.

``` r

#' define SoC
pfs_os_in_soc <- endpoint(name = c('pfs', 'os'), 
                          type = c('tte', 'tte'), 
                          generator = CorrelatedPfsAndOs3, 
                          h01 = 0.075, h02 = 0.024, h12 = 0.090)

soc <- arm(name = 'soc')
soc$add_endpoints(pfs_os_in_soc)

#' define low dose arm
pfs_os_in_low <- endpoint(name = c('pfs', 'os'), 
                          type = c('tte', 'tte'), 
                          generator = CorrelatedPfsAndOs3, 
                          h01 = 0.051, h02 = 0.026, h12 = 0.062)

low <- arm(name = 'low')
low$add_endpoints(pfs_os_in_low)

#' define high dose arm
pfs_os_in_high <- endpoint(name = c('pfs', 'os'), 
                           type = c('tte', 'tte'), 
                           generator = CorrelatedPfsAndOs3, 
                          h01 = 0.040, h02 = 0.030, h12 = 0.047)

high <- arm(name = 'high')
high$add_endpoints(pfs_os_in_high)
```

We can request for a summary report of, e.g., the high dose arm, by
printing the arm object in R console. The medians of `PFS` and `OS`
matches to the settings very well.

``` r

high
```

CjwhRE9DVFlQRSBodG1sPgo8aHRtbD4KPGhlYWQ+CiAgICA8bWV0YSBjaGFyc2V0PSJVVEYtOCI+CiAgICA8dGl0bGU+QXJtIE5hbWU6IGhpZ2g8L3RpdGxlPgogICAgPHN0eWxlPgogICAgICAgIGJvZHkgewogICAgICAgICAgICBmb250LWZhbWlseTogQXJpYWwsIHNhbnMtc2VyaWY7CiAgICAgICAgICAgIG1hcmdpbjogMjBweDsKICAgICAgICAgICAgYmFja2dyb3VuZC1jb2xvcjogd2hpdGU7CiAgICAgICAgICAgIGRpc3BsYXk6IGZsZXg7CiAgICAgICAgICAgIGZsZXgtZGlyZWN0aW9uOiBjb2x1bW47CiAgICAgICAgICAgIGFsaWduLWl0ZW1zOiBjZW50ZXI7CiAgICAgICAgfQogICAgICAgIGgxIHsKICAgICAgICAgICAgY29sb3I6IGJsYWNrOwogICAgICAgICAgICB0ZXh0LWFsaWduOiBjZW50ZXI7CiAgICAgICAgICAgIG1hcmdpbi1ib3R0b206IDIwcHg7CiAgICAgICAgICAgIGZvbnQtc2l6ZTogMjBweDsKICAgICAgICB9CiAgICAgICAgLnN1YnRpdGxlIHsKICAgICAgICAgICAgdGV4dC1hbGlnbjogY2VudGVyOwogICAgICAgICAgICBjb2xvcjogIzY2NjsKICAgICAgICAgICAgbWFyZ2luLWJvdHRvbTogMjBweDsKICAgICAgICAgICAgZm9udC1zaXplOiAxNnB4OwogICAgICAgIH0KICAgICAgICB0YWJsZSB7CiAgICAgICAgICAgIGJvcmRlci1jb2xsYXBzZTogY29sbGFwc2U7CiAgICAgICAgICAgIGZvbnQtc2l6ZTogMTRweDsKICAgICAgICAgICAgYm9yZGVyOiAxcHggc29saWQgIzk5OTsKICAgICAgICAgICAgd2lkdGg6IGF1dG87CiAgICAgICAgICAgIG1hcmdpbjogMCBhdXRvOwogICAgICAgIH0KICAgICAgICB0aCB7CiAgICAgICAgICAgIGJhY2tncm91bmQtY29sb3I6ICNmMGYwZjA7CiAgICAgICAgICAgIGNvbG9yOiBibGFjazsKICAgICAgICAgICAgcGFkZGluZzogMTBweDsKICAgICAgICAgICAgdGV4dC1hbGlnbjogbGVmdDsKICAgICAgICAgICAgZm9udC13ZWlnaHQ6IG5vcm1hbDsKICAgICAgICAgICAgYm9yZGVyOiAxcHggc29saWQgIzk5OTsKICAgICAgICAgICAgd2hpdGUtc3BhY2U6IG5vd3JhcDsKICAgICAgICAgICAgZm9udC1zaXplOiAxNHB4OwogICAgICAgIH0KICAgICAgICB0ZCB7CiAgICAgICAgICAgIHBhZGRpbmc6IDEwcHg7CiAgICAgICAgICAgIGJvcmRlcjogMXB4IHNvbGlkICM5OTk7CiAgICAgICAgICAgIHZlcnRpY2FsLWFsaWduOiB0b3A7CiAgICAgICAgICAgIGxpbmUtaGVpZ2h0OiAxLjQ7CiAgICAgICAgICAgIGZvbnQtc2l6ZTogMTRweDsKICAgICAgICB9CiAgICAgICAgLm5vLWNvbCB7CiAgICAgICAgICAgIHRleHQtYWxpZ246IGNlbnRlcjsKICAgICAgICAgICAgd2hpdGUtc3BhY2U6IG5vd3JhcDsKICAgICAgICB9CiAgICAgICAgLnZhcmlhYmxlLWNvbCB7CiAgICAgICAgICAgIHdoaXRlLXNwYWNlOiBub3dyYXA7CiAgICAgICAgfQogICAgICAgIC5zdGF0cy1jb2wgewogICAgICAgIH0KICAgICAgICAuZnJlcXMtY29sIHsKICAgICAgICAgICAgbGluZS1oZWlnaHQ6IDIwcHg7CiAgICAgICAgfQogICAgICAgIC5ncmFwaC1jb2wgewogICAgICAgICAgICB0ZXh0LWFsaWduOiBjZW50ZXI7CiAgICAgICAgICAgIHdoaXRlLXNwYWNlOiBub3dyYXA7CiAgICAgICAgICAgIHZlcnRpY2FsLWFsaWduOiB0b3A7CiAgICAgICAgfQogICAgICAgIGltZyB7CiAgICAgICAgICAgIGRpc3BsYXk6IGJsb2NrOwogICAgICAgICAgICBtYXJnaW46IDAgYXV0bzsKICAgICAgICAgICAgdmVydGljYWwtYWxpZ246IHRvcDsKICAgICAgICB9CiAgICA8L3N0eWxlPgo8L2hlYWQ+Cjxib2R5PgogICAgPGgxPkFybSBOYW1lOiBoaWdoPC9oMT4KICAgIDxkaXYgY2xhc3M9InN1YnRpdGxlIiBzdHlsZT0idGV4dC1hbGlnbjogbGVmdDsiPgogICAgICAgIEVuZHBvaW50cyAoMik6cGZzLCBvczxicj4KICAgIDwvZGl2PgoKICAgIDx0YWJsZT4KICAgICAgICA8dGhlYWQ+CiAgICAgICAgICAgIDx0cj4KICAgICAgICAgICAgICAgIDx0aCBjbGFzcz0ibm8tY29sIj5ObzwvdGg+CiAgICAgICAgICAgICAgICA8dGggY2xhc3M9InZhcmlhYmxlLWNvbCI+VmFyaWFibGU8L3RoPgogICAgICAgICAgICAgICAgPHRoIGNsYXNzPSJzdGF0cy1jb2wiPlN0YXRzIC8gRnJlcXM8L3RoPgogICAgICAgICAgICAgICAgPHRoIGNsYXNzPSJncmFwaC1jb2wiPkdyYXBoPC90aD4KICAgICAgICAgICAgPC90cj4KICAgICAgICA8L3RoZWFkPgogICAgICAgIDx0Ym9keT4KICAgICAgICAgICAgPHRyPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJuby1jb2wiPjE8L3RkPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJ2YXJpYWJsZS1jb2wiPnBmczxicj5bdGltZS10by1ldmVudF08L3RkPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJzdGF0cy1jb2wiPk1lZGlhbiB0aW1lOiAxMC4wOTxicj5FdmVudHM6IDEwMDAwPGJyPk1pc3Npbmc6IDAgKDAlKTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9ImdyYXBoLWNvbCI+PGltZyBzcmM9ImRhdGE6aW1hZ2UvcG5nO2Jhc2U2NCxpVkJPUncwS0dnb0FBQUFOU1VoRVVnQUFBSGdBQUFCUUNBSUFBQUJkK1NiZUFBQUFDWEJJV1hNQUFBN0RBQUFPd3dISGI2aGtBQUFJRUVsRVFWUjRuTzJjWFV3VGF4ckgzeGxHV2twckxhVzAxTGlvUkN1aDdTbWZ3UzBpME5YZ3NTU3JzUkdqWGhFakppWitKZDZSS0RlYWVDRTNKaWE3U3phdWlKeXo3QUs2eUpkeWlCK0ZsVU1SbFpQV2xYb3NMUzFTc0ZBS0xaM09YbkJpMkpYcDlHTTYybkYrVjlCNTU1bC8vek45WnQ2UFp5QU13d0JEN0lHL3RJQnZCY1pvaW1DTXBnZ1krTjNPRDA2My8wc0xvVHNKMmI4cmczaStkejhOeldYSnhNejFIVE9RNHJ5RUYvYXB4RzNLTFFtNGpXN2Z2bTJ4V0Z3dTE5V3JWd0VBTnB0dFltS2lzTENRT3BueEQ1eWVVMTVSVVZHYW1ieU0vNWczUFQxdHRWcHYzcnk1OHUvSXlNaWxTNWVvMFVjYklOVHhxS2x6VVNUZCtGMzVkMEZTaDgxbUt5Z29zRnF0QUFDcjFWcFlXTGp5TjBPSUlMQ282SStIV01tY01OTHp4bzBidlY2djAra1VDb1d4VTBZellBQWxoZVh5Q2dxRjR1WExsN0VRUkZjaWZNN0l6czUrL2ZvMXVWTG9UWVJHcTFRcWc4RkFyaFI2RTZIUitmbjVRME5ENUVxaE54RWFMWmZMeldiendzSUN1V3BvVElSR0l3Z2lrOG1ZTkIwNlNPL2YvbUwyQzRTSjY3TVAvMEdHaExGblVWSFJ3TUFBMHo4TUVUZ2xSWml5SVNHQkwrRGpYOXpqNCtPam82TW9pcTcrY09mT25YcTlQdVlDYVFPR1lSaUcrYTN2clg0TUQ1MU9wMVFxazVLU1ZuOW9NcGt5TXpOeDkySDRYNkNmL3Q3aDVTR1lseWY3dm1nei9yalM2aTc0cHpPVW5wNCtNaklpa1Vpb3VDTGlISmpQd3dJQkZPUHllRkI0ZTBJUVZGeGMvT1RKazlnSW94dUlhdS8zRWUrc1ZxdWZQbjE2Nk5BaEVnWFJsYWlHK291TGl4OC9ma3lXRkhvVGxkRTVPVGttazhuajhaQ2xoc1pFWlRTQ0lFcWxjbmg0bUN3MU5DYmFXVUxtZmhnaTBScXQwV2g2ZTN0SmtVSnY0QmNHdzBCN2EydkhzQ01ReWY2N2R1MGFIaDVtMGpRaDhJTDUzMCtNYnJBd1B4L1JHancybTUyWGw4ZGtEMElnRE1NQUFLak40aEJ2a3VMMERFdEtTa1pIUjVlV2xwYVdsajdmZXVYS2xVOHJFUmp3Z0YvMGRuWjM5encwemJQd2U0YWRuWjE2dlQ0bEpXWE5yUlVWRlE4ZVBJaVZRTG9Bejh5aWdRQ0t6bjBNa2pvNEhBNmZ6NGVndFUrRlNxVnlPcDBURXhPeDBrZ0xrRExkL2loRFFCQzBkKy9lKy9mdjE5VFVrS0tKbHBDejJxNnFxcXFwcVltVVVIU0ZIS1BMeTh2ZnZIbGpzVmhJaVVaTHlERWFRUkN0VnR2ZTNrNUtORnBDMmtMZEkwZU8zTGx6aDZ4bzlJTTBvMHRLU3N4bU01TTk4SURSUmRmTUI5TXZKcGN2dWtBSkNRazZuWTY1SmVJQmUzL3RhL3pybi8vNTJPNkp1Z3p1MkxGakRRME5HRk5QdHlZWWhtRkxNMVAvK1RYSUxQajU4K2UxV2kyWHl5V2M2MVdwVkgxOWZlVE1HOU1MMlBHeXY2ZC82SmZGSkJIK0ZIaGxaV1ZsWlNXYnpTWThiU2RQbm14b2FDRHpRcUFMY04rQUwxVXN3a1lIeHZBTHMwcExTN1ZhYldKaUltRzRxcXFxam80T2g4TkJwa1phQUdGZWw4UHBZUXNsL0tBMmZyNnVBNDhMRnk2Z0tGcGZYMCthUm5vUVlvcXhXcTFTcVRTVWxuYTdYU2dVdm4vL1BvcUVSa1BJcnl3VWk4WFYxZFhYcjE4blBYSmNFNU1Tem5Qbnp0MjZkWXZKMUt1SmlkRVNpYVM2dXZyaXhZdXhDQjZueEtvb3ViYTJ0cXVyYTJ4c0xFYng0dzU0ZVg1MmZobGdQcStQMUE0ZGw4dXRyYTA5Y2VMRS82MnEvbWFCLy9IRDhMTWZiM2Y5MkR1NFRITG9VNmRPc1Znc3BwaDVCZVQzT2FtSW90RFYrek9NbjBWYVcxdE5KdE9hVStCQmdHRzR1YmxacFZMbDV1WWVPSEFnV3FWeERySkptZW1jOVVyejVINThvMSs5ZW1VMEd2MytzRi9xSVJLSjJ0dmI5KzNibDVhV3BsYXJvMUlhNy96d3ArNGh3ODk5amUwdmxvTTliNGZlWWZtYzd1NXVrVWpVMzk4ZjJlNzBBQzdPUy9oZ244TGtoVm5obEdTRnhaNDllKzdldmF2VDZkcmEybUoxaksrZkVFOUlORmYwQ2dhRElTTWo0L0xseXlpS1JoTW5UcUh1NVQ0cWxXcHdjTENycSt2dzRjTk9wNU95NDM0bFVQb1dKYkZZL09qUm80eU1ESVZDMGRMU2duMVRjekVoWHZuUnA0N1Y2UFY2aFVJaGw4dWJtNXNYRnhmSkN2czE4MldNWHFHdHJVMmowYVNtcHA0K2ZicWpvOFB2eDU5TWkzOStXN1pMU09nRC8rRmlOcHVibXBydTNidG5OcHRMUzB0Mzc5NWRVRkNnVkNwRG1kQ0pJeUt2bkNXZGQrL2VQWHo0OE5telo0T0RnK1BqNCtucDZaczNiODdQejVmSlpOdTJiWk5LcFdLeG1Ndmx4azVBVElFTVhmK3lCMkRBMmxTd08xdUljMnQwT0J6ajQrTUhEeDZjbkp5a1JwYlg2N1ZZTEcvZnZuMysvTG5SYURTYnpUYWJiV3BxS2hBSXBLU2s4UGw4aVVRQ3czQnljaktIdytIeGVBQUFnVUFBd3pDZnp3Y0E4SGc4QkVFQUFCd09oOFZpQVFEWWJIWlNVdEp2M3htQ05tellRS2hoM2JwMTRaNVhEb2VEVjdBZDBvci8vZnYzajQyTitmMytMNzRReWVQeHpNek11Rnd1dTkyT1laamI3Zlo0UEc2M0c4T3dqeDgvb2lnNk56Y0hBSmlibTFzWk5WeFlXUEQ1ZkFDQXhjWEZUMk0xZ1VEQTVYSVJIbXQ1ZWRudGRvY2xiOHVXTFhpbFU2R21Eb1lvUWZnOHpCNUFRVGhGOS9YMTlYVjFkUUtCSUhnekZFV25wNmZGWWpGaFFMdmRucGFXQmdjWlB3UUFBREE3TzdzNkErRGg4WGg4UGg5aGN2RDcvVE16TTJscGFZVHlKaWNuSlJJSlhzSERKNXhPNTQwYk40NGVQYnJtMWtpSzdnVUNRVmxaMmJWcjE0STNzMWdzeDQ4ZjcrbnBJUXlvVnFzYkd4c0pYMGR4OXV4WmpVWlRXVmtadkZsalk2UFJhS3lycXd2ZXpHUXluVGx6SnBUcW05emMzSmFXbHBYc0g0U2FtcHFWdThXYVJES1NKSkZJWkRMWjFxMWJnemRidjM1OVZsWVdZVE1BUUhaMmRsWldGdUZQUkNhVEtSUUt3b0J5dVJ5Q0lNSm1pWW1KSWNxVHkrVTdkdXdnL0NWdDM3NWRKQkxoYlEzMU9ab2hTcGczUmxNRVl6UkZNRVpUQkdNMFJUQkdVd1JqTkVVd1JsTUVZelJGTUVaVEJHTTBSVEJHVThSL0FXYzRUeTAvNmVkbEFBQUFBRWxGVGtTdVFtQ0MiIGFsdD0iS00gY3VydmUiPjwvdGQ+CiAgICAgICAgICAgIDwvdHI+CiAgICAgICAgICAgIDx0cj4KICAgICAgICAgICAgICAgIDx0ZCBjbGFzcz0ibm8tY29sIj4yPC90ZD4KICAgICAgICAgICAgICAgIDx0ZCBjbGFzcz0idmFyaWFibGUtY29sIj5vczxicj5bdGltZS10by1ldmVudF08L3RkPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJzdGF0cy1jb2wiPk1lZGlhbiB0aW1lOiAyMC4xNTxicj5FdmVudHM6IDEwMDAwPGJyPk1pc3Npbmc6IDAgKDAlKTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9ImdyYXBoLWNvbCI+PGltZyBzcmM9ImRhdGE6aW1hZ2UvcG5nO2Jhc2U2NCxpVkJPUncwS0dnb0FBQUFOU1VoRVVnQUFBSGdBQUFCUUNBTUFBQURsUlVHN0FBQUM1VkJNVkVVQUFBQUhCd2NKQ1FrTURBd09EZzRQRHc4UUVCQVJFUkVTRWhJVEV4TVVGQlFWRlJVV0ZoWVhGeGNZR0JnWkdSa2FHaG9iR3hzY0hCd2RIUjBnSUNBaUlpSWpJeU1rSkNRbUppWXBLU2txS2lvdUxpNHZMeTh5TWpJek16TTFOVFUyTmpZNU9UazZPam85UFQwK1BqNC9QejlDUWtKRFEwTkVSRVJIUjBkS1NrcExTMHRNVEV4TlRVMVFVRkJTVWxKVFUxTlVWRlJWVlZWV1ZsWmJXMXRjWEZ4ZFhWMWlZbUprWkdSbFpXVm1abVpuWjJkb2FHaHFhbXByYTJ0c2JHeHRiVzF1Ym01dmIyOXljbkowZEhSMWRYVjJkblozZDNkNGVIaDVlWGw2ZW5wN2UzdDhmSHg5ZlgxK2ZuNS9mMytBZ0lDRGc0T0VoSVNGaFlXRm5OaUdob2FIaDRlSWlJaUppWW1LaW9xTGlxT0xpNHVNakl5TmpZMlBqNCtRa0pDUmtaR1NpbldTa3BLWGw1ZVptWm1hbnEyZW5wNmdvS0Nob2FHaW9xS2pvNk9rb2JXa3BLU21wcWFubXJxb25MeW9xS2lwcWFtcW03cXFxcXFycTZ1c3JLeXNyckN0cEx1dnFzQ3ZyNit2dGMyd3M4eXhzYkd5c3JLenM3TzB0TFMxdGJXMnNjVzNwTFMzdDdlM3Z0UzRwYU80c3NlNHVMaTV1YnE1dTlDNXY5VzZ1YnE2dXJxN29weTd1N3U4dkx5OXZiMjl5dUMrcXJTKzBlaS9wYksvdjcvQXBiTEFyTGJBd01EQndjSEIwK3JDK2YvRXhNVEZyWmpHeHNiSHNhL0l5TWpKeWNuTXpNek16ODNOdEsvTnpjM096czdPME0vUHViWFF1N2ZRenM3USsvL1IrLy9VMU5UVjFkWFcxdGJXMmZEWHRyL1gxOWZZMk5qWSsvL1oyZG5aKy8vYTJ0cmIyOXZiL1AvZDNkM2YvUC9nNE9EaXpkRGk0dUxrNU9UbDVlWGwvUC9tenIzbTV1Ym0rdkxuNStmbi9mL28wc0RvNXVmbzZPam8vZi9wNmVucTNPSHI2K3ZzNnV6cy9mL3Q2dG50N2UzdC9mL3U3dTd2Nysvdi92L3c4UER3K2YveDZldng4Zkh5OHZMeSt2L3kvdi96OC9QeisvLzA5ZjMxMTYvMTlmWDI5dmI0K1BqNStmbjUvdi81Ly8vNjh1NzYrdnI2Ly8vNysvdjg1ZUw4OXZEOTZiNzk3ZXY5L2YzKytmaisvdjcvK083LytmSC8rL1AvL3ZiLy8vOE54UTM2QUFBQUNYQklXWE1BQUE3REFBQU93d0hIYjZoa0FBQURDVWxFUVZSb2dlM1paMVRUVUJRSDhLcWdaWU5hM0lyZ3FJSWlCVUZSY09JV0oxSUh1T3BDVVhCUFVPUEFWU2NxRGtUY0V6ZUtnNHBiRkRmdWdhRGlYbmcvQzJoQ1h4S1FjK1RsSG8rOVg5TC9UWHArT2EvdFMvb2lBNlNTR1dESjRLeVVaemp3MkMycjlxTEFTY3p5SjJ3SThtc0xvTnNzRFF6dzZUWWJBcjJOQVJZcnBZRS9qbHh3bFVzNmE0QmI4cStTd0QrZTY2VWNHTW9ma2dRbVVpN2NaREFTUE1JTkNUNWpnd1NENGpnUzdCYUVCQTlvTGdXOFpNaWtJenc0eGs0S2VPdkVhUmZaa01CWTVHd3lqRjVLQUFPOFA4c0dWYVhpdVZ1SHRSTEFheUxtbmVUU3I2RUczeTRTd0R1Wk9UZjRjR1FOQ1dBaS9ZWXpqQi9od09BWWhnU3JXeVBCTWRXUTRIZnlWQndZSEtkVGgzZHZta3JlK3VSV1FBdnE4TVkrazA4STRYZ0ZkVmgveW5Rd0xzYStMSGVVTnJ3cllpRTNjNlhGV2JFdld3YlFobGN3c3dSemRYWXRyVWtiSmxJZW5HbHlGd2NHNTFBa2VKUUtDVTZWcCtIQTREUUJDUTUycGd0L3VIbmd0U2o4MUNTWkt2eGlZTTk3b2pBMFZWT0Y0ZHMxYnNwczVWUkNiOWMyeFdlYThLVkY2OTZ5SVZKanFyL1BucUVKajk2eGVnK1hpS0dHNGZWb3d0OHYzODlMSkp4dWZvb2lUQ1FTaG81ZVNQQjFpcitvQW1IdzZvb0V4NXRkd0lHaFRXTnE4SnZIWDE3bEQ5K3hpYUlGajVrN2UzMytNSVJXenFRRW56NS84QmdicHFqbGdnT2NLUDFYbG1XbFBPQVdVYnMxTkJJY2tHaTJqQTVNckZjTGh4b2d5dnd3RlRpSldjbGRKRVJoR0tvNFJ3TW1raWdNM1czMzQ4QVFiQkdDQThQMml1NFBVV0JJODdicG40NEJaOThJMVMvVHV5aS9aSVdHczhmYnZhUjl2MzFGOWNCQ2RHVXZ2MG9QYTJSclVzZEhzeUh4NzNsaVplOUt0T1VmMzZBTDgvZXdzNWFaS3FyVWN2SDA4UnVrQ1JrM1hxdlZSc2NLS2k1QnBMakxMTEVpVUxkczZjS2VjSEpDckRaRW8yN1h6Tk5WMVVDcFZGYXZLcWdLQ3BHcXpjSEVVRXRZNUNKcVRnV1c0cCtsVlNFNmxzS09YTkJ4MUljRnB6TE1tZis1OUJWMDFDNzhqcitLMytubHl1LzA4Q2dRbnQrZTMyRTY4RHN6Ty9FNzRaMEZIVjkrWjRiK3BmMC9mR0p1Z0Eyd0FUYkEveHo4RS96Y2tWd3h0cEVzQUFBQUFFbEZUa1N1UW1DQyIgYWx0PSJLTSBjdXJ2ZSI+PC90ZD4KICAgICAgICAgICAgPC90cj4KICAgICAgICAgICAgPHRyPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJuby1jb2wiPjM8L3RkPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJ2YXJpYWJsZS1jb2wiPnBmc19ldmVudDxicj5bZXZlbnQgaW5kaWNhdG9yXTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9InN0YXRzLWNvbCI+MTogMTAwMDAgKDEwMCUpPGJyPk1pc3Npbmc6IDAgKDAlKTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9ImdyYXBoLWNvbCI+PGltZyBzcmM9ImRhdGE6aW1hZ2UvcG5nO2Jhc2U2NCxpVkJPUncwS0dnb0FBQUFOU1VoRVVnQUFBSGdBQUFBb0NBTUFBQUFDTk00WEFBQUFMVkJNVkVXWm1abW9xS2lycTZ1dHJhMndzTEMydHJhNXVibS92Ny9JeU1qTnpjM1QwOVBmMzkvbDVlWHI2K3YvLy8vVCtzUStBQUFBQ1hCSVdYTUFBQTdEQUFBT3d3SEhiNmhrQUFBQVNVbEVRVlJZaGUzV3VRR0FNQkRFd09VSFA5ZC91UzVEQkZJRGt5b0ZsUkdvdmplaVMxaFlXRmhZK0kvdzloS2RtUWRUc1BYQjRQbEJjTCtGaFlXRmhZV0ZhWGc4RU15d1ZRdmtVTnAwSGJFSm1RQUFBQUJKUlU1RXJrSmdnZz09IiBhbHQ9ImJhcnBsb3QiIHN0eWxlPSJoZWlnaHQ6IGF1dG87IHdpZHRoOiAxMjBweDsiPjwvdGQ+CiAgICAgICAgICAgIDwvdHI+CiAgICAgICAgICAgIDx0cj4KICAgICAgICAgICAgICAgIDx0ZCBjbGFzcz0ibm8tY29sIj40PC90ZD4KICAgICAgICAgICAgICAgIDx0ZCBjbGFzcz0idmFyaWFibGUtY29sIj5vc19ldmVudDxicj5bZXZlbnQgaW5kaWNhdG9yXTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9InN0YXRzLWNvbCI+MTogMTAwMDAgKDEwMCUpPGJyPk1pc3Npbmc6IDAgKDAlKTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9ImdyYXBoLWNvbCI+PGltZyBzcmM9ImRhdGE6aW1hZ2UvcG5nO2Jhc2U2NCxpVkJPUncwS0dnb0FBQUFOU1VoRVVnQUFBSGdBQUFBb0NBTUFBQUFDTk00WEFBQUFMVkJNVkVXWm1abW9xS2lycTZ1dHJhMndzTEMydHJhNXVibS92Ny9JeU1qTnpjM1QwOVBmMzkvbDVlWHI2K3YvLy8vVCtzUStBQUFBQ1hCSVdYTUFBQTdEQUFBT3d3SEhiNmhrQUFBQVNVbEVRVlJZaGUzV3VRR0FNQkRFd09VSFA5ZC91UzVEQkZJRGt5b0ZsUkdvdmplaVMxaFlXRmhZK0kvdzloS2RtUWRUc1BYQjRQbEJjTCtGaFlXRmhZV0ZhWGc4RU15d1ZRdmtVTnAwSGJFSm1RQUFBQUJKUlU1RXJrSmdnZz09IiBhbHQ9ImJhcnBsb3QiIHN0eWxlPSJoZWlnaHQ6IGF1dG87IHdpZHRoOiAxMjBweDsiPjwvdGQ+CiAgICAgICAgICAgIDwvdHI+CiAgICAgICAgPC90Ym9keT4KICAgIDwvdGFibGU+CjwvYm9keT4KPC9odG1sPgo=

## Define a Trial

With three arms, we can define a trial using the function
[`trial()`](https://zhangh12.github.io/TrialSimulator/reference/trial.md).
Recruitment curve are specified through `enroller` with a built-in
function `StaggeredRecruiter` of piecewise constant rate. The end of the
trial is controlled through a pre-defined milestone later. Note that if
`seed = NULL`, `TrialSimulator` will pick a seed for the purpose of
reproducibility.

``` r

accrual_rate <- data.frame(end_time = c(10, Inf),
                           piecewise_rate = c(30, 50))
trial <- trial(
  name = 'Trial-3415', n_patients = 1000,
  seed = 1727811904,
  enroller = StaggeredRecruiter, accrual_rate = accrual_rate,
  dropout = rexp, rate = -log(1 - 0.1)/18, ## 10% by month 18
  silent = TRUE
)

trial$add_arms(sample_ratio = c(1, 1, 1), soc, low, high) ## 1:1:1
trial
#>  ⚕⚕         Trial Name:  Trial-3415  
#>  ⚕⚕        Description:  Trial-3415  
#>  ⚕⚕     Number of Arms:  3  
#>  ⚕⚕    Registered Arms:  soc, low, high  
#>  ⚕⚕       Sample Ratio:  1, 1, 1  
#>  ⚕⚕ Number of Patients:  1000  
#>  ⚕⚕            Regimen:  not set  
#>  ⚕⚕        Random Seed:  1727811904
```

## Define Milestone and Action for Final Analysis

To ensure sufficient powers of testing `PFS` and `OS`, final analysis is
performed when we have at least 700 events for `OS` and 800 events for
`PFS`. In the action function, we compute one-sided p-value of `PFS`
using the proportional hazard Cox model, and one-sided p-value of `OS`
using the logrank test. This is consistent with the assumption of
illness-death model implemented in data generator
[`CorrelatedPfsAndOs3()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs3.md).
Note that five columns are available in locked data: `arm`, `pfs`, ‘os’,
‘pfs_event’, and ‘os_event’, which are used to construct model formula.
Estimates of hazard ratio are also computed. Built-in functions
`fitCoxph` and `fitLogrank` return data frames. Refer to their help
documants for more details.

``` r

action <- function(trial){
  
  locked_data <- trial$get_locked_data('final')
  
  pfs <- fitCoxph((Surv(pfs, pfs_event) ~ arm), placebo = 'soc', 
                  data = locked_data, alternative = 'less', 
                  scale = 'hazard ratio')
  
  os <- fitLogrank((Surv(os, os_event) ~ arm), placebo = 'soc', 
                   data = locked_data, alternative = 'less')
  
  ## Bonferroni test is applied to four hypotheses: 
  ## PFS_low, PFS_high, OS_low, and OS_high
  pfs$decision <- ifelse(pfs$p < .05/4, 'reject', 'accept')
  os$decision <- ifelse(os$p < .05/4, 'reject', 'accept')
  
  trial$save(
    value = pfs %>% filter(arm == 'low') %>% select(estimate, decision, info), 
    name = 'pfs_low')
  
  trial$save(
    value = pfs %>% filter(arm == 'high') %>% select(estimate, decision, info), 
    name = 'pfs_high')
  
  trial$save(
    value = os %>% filter(arm == 'low') %>% select(decision, info), 
    name = 'os_low')
  
  trial$save(
    value = os %>% filter(arm == 'high') %>% select(decision, info), 
    name = 'os_high')
  
}
```

Now we can define and register the milestone to a listener, which
monitors the trial for us through a controller

``` r

final <- milestone(name = 'final', action = action, 
                   when = eventNumber(endpoint = 'pfs', n = 450, 
                                      arms = c('soc', 'high')) & 
                     eventNumber(endpoint = 'os', n = 550)
                   )

listener <- listener()
listener$add_milestones(final)
#> A milestone <final> is registered.

controller <- controller(trial, listener)
```

We can run a massive number of replicates in simulation to study
operating characteristics of a trial design by specifying `n` in
`Controller$run()`. The simulation results can be accessed by calling
the member function `get_output()` of the controller.

``` r

controller$run(n = 1000, plot_event = FALSE, silent = TRUE)
output <- controller$get_output()
```

``` r

output %>% 
  head(5) %>% 
  kable(escape = FALSE) %>% 
  kable_styling(bootstrap_options = "striped", 
                full_width = FALSE,
                position = "left") %>%
  scroll_box(width = "100%")
```

| trial | seed | milestone_time\_\<final\> | n_events\_\<final\>\_\<pfs\> | n_events\_\<final\>\_\<os\> | n_events\_\<final\>\_\<patient_id\> | n_events\_\<final\>\_\<arms\> | pfs_low\_\<estimate\> | pfs_low\_\<decision\> | pfs_low\_\<info\> | pfs_high\_\<estimate\> | pfs_high\_\<decision\> | pfs_high\_\<info\> | os_low\_\<decision\> | os_low\_\<info\> | os_high\_\<decision\> | os_high\_\<info\> | error_message |
|:---|---:|---:|---:|---:|---:|:---|---:|:---|---:|---:|:---|---:|:---|---:|:---|---:|:---|
| Trial-3415 | 1727811904 | 36.30115 | 769 | 550 | 1000 | c(“high”…. | 0.9455634 | accept | 524 | 0.7186429 | reject | 511 | accept | 381 | reject | 373 |  |
| Trial-3415 | 1324384826 | 36.01193 | 768 | 550 | 1000 | c(“high”…. | 0.8100537 | reject | 517 | 0.7885803 | reject | 519 | accept | 380 | reject | 373 |  |
| Trial-3415 | 1767496878 | 34.88384 | 775 | 550 | 1000 | c(“high”…. | 0.7731265 | reject | 522 | 0.8023016 | reject | 528 | reject | 381 | reject | 380 |  |
| Trial-3415 | 295939270 | 35.21148 | 747 | 550 | 1000 | c(“high”…. | 0.8732924 | accept | 514 | 0.7772976 | reject | 496 | accept | 388 | reject | 369 |  |
| Trial-3415 | 2110257267 | 34.37072 | 763 | 550 | 1000 | c(“high”…. | 0.8071533 | reject | 524 | 0.7257276 | reject | 511 | reject | 383 | reject | 372 |  |

For example, we can compute the powers and summarize the estimates of
hazard ratio for `PFS`.

``` r

output %>% 
  summarise(
    across(matches('_<decision>$'), ~ mean(. == 'reject') * 100, .names = 'Power_{.col}'), 
    across(matches('_<estimate>$'), ~ mean(.x), .names = 'HR_{.col}')
  ) %>%
  rename_with(~ sub('_<decision>$', '', .), starts_with('Power_')) %>%
  rename_with(~ sub('_<estimate>$', '', .), starts_with('HR_')) %>% 
  kable(col.name = NULL, digits = 3, align = 'r') %>% 
  add_header_above(c('Low', 'High', 'Low', 'High', 'Low', 'High'), align = 'r') %>% 
  add_header_above(c('PFS' = 2, 'OS' = 2, 'PFS' = 2)) %>% 
  add_header_above(c('Power (%)' = 4, 'Hazard Ratio' = 2)) %>% 
  kable_styling(full_width = TRUE)
```

[TABLE]

Note that `OS` does not satisfy the proportional hazard assumption, and
a composite condition on event numbers is used to trigger the final
analysis. Thus, the powers in the table above would not match to the
output from power calculation packages, which is as expected.
