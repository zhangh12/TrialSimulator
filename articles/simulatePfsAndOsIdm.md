# Simulate Correlated Progression-Free Survival and Overall Survival as Endpoints Under Illness-Death Model

Progression-free survival (PFS) and overall survival (OS) are commonly
used as confirmatory endpoints in clinical trials. These two endpoints
are typically highly correlated, and it is always the case that PFS
$`\leq`$ OS. A reliable algorithm for simulating both PFS and OS is
therefore of great interest.

Several methods have been proposed to achieve this, but many rely on
latent variables or copula-based approaches, making it difficult to
interpret and specify model parameters in practical settings. In this
vignette, we do not aim to provide a comprehensive review of existing
methods. Instead, we focus on a three-state illness-death model
consisting of the following states: initial (0), progression (1), and
death (2). For more details, refer to [Meller, Beyersmann, and Rufibach
(2019)](https://onlinelibrary.wiley.com/doi/abs/10.1002/sim.8295).

![A three-state illness-death model for PFS and OS.
](three_state_ill_death_model.png)

We consider the simplest case of the illness-death model, where all
transition hazards $`h(t)`$ are constant over time. A data generator of
this model is implemented in
[`TrialSimulator::CorrelatedPfsAndOs3()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs3.md),
which can be used to define endpoints in
[`TrialSimulator::endpoint()`](https://zhangh12.github.io/TrialSimulator/reference/endpoint.md).

Marginally, the survival functions of PFS and OS are given by

``` math
\Pr(\mbox{PFS} > t) = \exp\{-(h_{01} + h_{02})t\}
```

and

``` math
\Pr(\mbox{OS} > t)  = \exp\{-(h_{01} + h_{02})t\} + \frac{h_{01}}{h_{12}-h_{01}-h_{02}}\exp\{-(h_{01} + h_{02})t\} - \exp\{-h_{12}t\}
```

Thus, PFS follows an exponential distribution with rate
$`h_{01} + h_{02}`$, which is also referred to as the all-cause hazard.
Given the transition hazards $`h_{01}, h_{02}, h_{12}`$, a patient’s
trajectory can be simulated using the following algorithm:

- **Step 1**. Generate the time to progression $`t_{01}`$ from an
  exponential distribution with rate $`h_{01} + h_{02}`$.

- **Step 2**. Draw a Bernoulli sample with success probability
  $`\frac{h_{02}}{h_{01} + h_{02}}`$. If successful, the patient dies
  immediately, i.e., time to death $`t_{02} = t_{01}`$, and the
  simulation ends. Otherwise, proceed to Step 3.

- **Step 3**. Generate the time from progression to death $`t_{12}`$
  from an exponential distribution with rate $`h_{12}`$. Then, time to
  death $`t_{02} = t_{01} + t_{12}`$, and the simulation ends.

## Reparameterization

Although statistical methods exist for estimating transition hazards
when data are available (e.g., the R package `simIDM`), in simulation
studies for trial planning, it is common to specify these hazard
parameters based on limited information. A more intuitive way to define
PFS and OS is through their medians and correlation coefficient. In this
section, we describe a reparameterization strategy that maps the medians
and correlation to the transition hazards.

Let $`m_1`$ and $`m_2`$ denote the medians of PFS and OS, respectively.
Then we have

``` math
h_{01} + h_{02} = \frac{\log(2)}{m_1} \tag{1}
```

and

``` math
\frac{1}{2} = \exp\{-(h_{01} + h_{02})m_2\} + \frac{h_{01}}{h_{12}-h_{01}-h_{02}}\exp\{-(h_{01} + h_{02})m_2\} - \exp\{-h_{12}m_2\}
```
Through algebraic manipulation, we obtain

``` math
h_{01} = \frac{(\frac{1}{2} - \exp\{-\log(2) \frac{m_2}{m_1}\}) (h_{12} - \log(2) \frac{1}{m_1})}{
      (\exp\{-\log(2) \frac{m_2}{m_1}\} - \exp\{-h_{12} m_2\})}
      \tag{2}
```

This implies that, for given medians $`m_1`$ and $`m_2`$, we can perform
a grid search over values of $`h_{12}`$. For each candidate value, we
compute $`h_{01}`$ and $`h_{02}`$ using equations (1) and (2),
respectively. Then, we simulate a large dataset using
[`TrialSimulator::CorrelatedPfsAndOs3()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs3.md)
and calculate the Pearson correlation between PFS and OS. We select the
value of $`h_{12}`$ (and the corresponding $`h_{01}, h_{02}`$) that
yields the desired correlation.

This reparameterization of the three-state illness-death model enables
us to specify correlated PFS and OS based on their medians and
correlation, which is more interpretable and practical in clinical trial
design. The `TrialSimulator` package provides a dedicated function,
`solveThreeStateModel`, to facilitate this process.

## Example

Suppose we aim to simulate PFS with a median of 5 and OS with a median
of 12, targeting a correlation of 0.6 between them.

``` r

pars <- solveThreeStateModel(median_pfs = 5, median_os = 12, 
                             corr = seq(.55, .65, by = .05), 
                             h12 = seq(.05, .15, length.out = 50))
plot(pars)
#>   corr       h01        h02        h12       error
#> 1 0.55 0.0997785 0.03885093 0.08877551 0.001158721
#> 2 0.60 0.1080742 0.03055522 0.10102041 0.003826014
#> 3 0.65 0.1214222 0.01720720 0.11938776 0.004866790
```

![](simulatePfsAndOsIdm_files/figure-html/laiela-1.png)

The result suggests that using $`h_{01} = 0.11`$, $`h_{02} = 0.03`$, and
$`h_{12} = 0.10`$ may achieve the desired specifications. To verify
this, we simulate PFS and OS data using

``` r

pfs_and_os <- endpoint(name = c('pfs', 'os'), 
                       type = c('tte', 'tte'), 
                       generator = CorrelatedPfsAndOs3, 
                       h01 = .11, h02 = .03, h12 = .10, 
                       pfs_name = 'pfs', os_name = 'os')
pfs_and_os
```

CjwhRE9DVFlQRSBodG1sPgo8aHRtbD4KPGhlYWQ+CiAgICA8bWV0YSBjaGFyc2V0PSJVVEYtOCI+CiAgICA8dGl0bGU+RW5kcG9pbnRzICgyKTwvdGl0bGU+CiAgICA8c3R5bGU+CiAgICAgICAgYm9keSB7CiAgICAgICAgICAgIGZvbnQtZmFtaWx5OiBBcmlhbCwgc2Fucy1zZXJpZjsKICAgICAgICAgICAgbWFyZ2luOiAyMHB4OwogICAgICAgICAgICBiYWNrZ3JvdW5kLWNvbG9yOiB3aGl0ZTsKICAgICAgICAgICAgZGlzcGxheTogZmxleDsKICAgICAgICAgICAgZmxleC1kaXJlY3Rpb246IGNvbHVtbjsKICAgICAgICAgICAgYWxpZ24taXRlbXM6IGNlbnRlcjsKICAgICAgICB9CiAgICAgICAgaDEgewogICAgICAgICAgICBjb2xvcjogYmxhY2s7CiAgICAgICAgICAgIHRleHQtYWxpZ246IGNlbnRlcjsKICAgICAgICAgICAgbWFyZ2luLWJvdHRvbTogMjBweDsKICAgICAgICAgICAgZm9udC1zaXplOiAyMHB4OwogICAgICAgIH0KICAgICAgICAuc3VidGl0bGUgewogICAgICAgICAgICB0ZXh0LWFsaWduOiBjZW50ZXI7CiAgICAgICAgICAgIGNvbG9yOiAjNjY2OwogICAgICAgICAgICBtYXJnaW4tYm90dG9tOiAyMHB4OwogICAgICAgICAgICBmb250LXNpemU6IDE2cHg7CiAgICAgICAgfQogICAgICAgIHRhYmxlIHsKICAgICAgICAgICAgYm9yZGVyLWNvbGxhcHNlOiBjb2xsYXBzZTsKICAgICAgICAgICAgZm9udC1zaXplOiAxNHB4OwogICAgICAgICAgICBib3JkZXI6IDFweCBzb2xpZCAjOTk5OwogICAgICAgICAgICB3aWR0aDogYXV0bzsKICAgICAgICAgICAgbWFyZ2luOiAwIGF1dG87CiAgICAgICAgfQogICAgICAgIHRoIHsKICAgICAgICAgICAgYmFja2dyb3VuZC1jb2xvcjogI2YwZjBmMDsKICAgICAgICAgICAgY29sb3I6IGJsYWNrOwogICAgICAgICAgICBwYWRkaW5nOiAxMHB4OwogICAgICAgICAgICB0ZXh0LWFsaWduOiBsZWZ0OwogICAgICAgICAgICBmb250LXdlaWdodDogbm9ybWFsOwogICAgICAgICAgICBib3JkZXI6IDFweCBzb2xpZCAjOTk5OwogICAgICAgICAgICB3aGl0ZS1zcGFjZTogbm93cmFwOwogICAgICAgICAgICBmb250LXNpemU6IDE0cHg7CiAgICAgICAgfQogICAgICAgIHRkIHsKICAgICAgICAgICAgcGFkZGluZzogMTBweDsKICAgICAgICAgICAgYm9yZGVyOiAxcHggc29saWQgIzk5OTsKICAgICAgICAgICAgdmVydGljYWwtYWxpZ246IHRvcDsKICAgICAgICAgICAgbGluZS1oZWlnaHQ6IDEuNDsKICAgICAgICAgICAgZm9udC1zaXplOiAxNHB4OwogICAgICAgIH0KICAgICAgICAubm8tY29sIHsKICAgICAgICAgICAgdGV4dC1hbGlnbjogY2VudGVyOwogICAgICAgICAgICB3aGl0ZS1zcGFjZTogbm93cmFwOwogICAgICAgIH0KICAgICAgICAudmFyaWFibGUtY29sIHsKICAgICAgICAgICAgd2hpdGUtc3BhY2U6IG5vd3JhcDsKICAgICAgICB9CiAgICAgICAgLnN0YXRzLWNvbCB7CiAgICAgICAgfQogICAgICAgIC5mcmVxcy1jb2wgewogICAgICAgICAgICBsaW5lLWhlaWdodDogMjBweDsKICAgICAgICB9CiAgICAgICAgLmdyYXBoLWNvbCB7CiAgICAgICAgICAgIHRleHQtYWxpZ246IGNlbnRlcjsKICAgICAgICAgICAgd2hpdGUtc3BhY2U6IG5vd3JhcDsKICAgICAgICAgICAgdmVydGljYWwtYWxpZ246IHRvcDsKICAgICAgICB9CiAgICAgICAgaW1nIHsKICAgICAgICAgICAgZGlzcGxheTogYmxvY2s7CiAgICAgICAgICAgIG1hcmdpbjogMCBhdXRvOwogICAgICAgICAgICB2ZXJ0aWNhbC1hbGlnbjogdG9wOwogICAgICAgIH0KICAgIDwvc3R5bGU+CjwvaGVhZD4KPGJvZHk+CiAgICA8aDE+RW5kcG9pbnRzICgyKTwvaDE+CiAgICA8ZGl2IGNsYXNzPSJzdWJ0aXRsZSIgc3R5bGU9InRleHQtYWxpZ246IGxlZnQ7Ij4KICAgICAgICBwZnMsIG9zPGJyPgogICAgPC9kaXY+CgogICAgPHRhYmxlPgogICAgICAgIDx0aGVhZD4KICAgICAgICAgICAgPHRyPgogICAgICAgICAgICAgICAgPHRoIGNsYXNzPSJuby1jb2wiPk5vPC90aD4KICAgICAgICAgICAgICAgIDx0aCBjbGFzcz0idmFyaWFibGUtY29sIj5WYXJpYWJsZTwvdGg+CiAgICAgICAgICAgICAgICA8dGggY2xhc3M9InN0YXRzLWNvbCI+U3RhdHMgLyBGcmVxczwvdGg+CiAgICAgICAgICAgICAgICA8dGggY2xhc3M9ImdyYXBoLWNvbCI+R3JhcGg8L3RoPgogICAgICAgICAgICA8L3RyPgogICAgICAgIDwvdGhlYWQ+CiAgICAgICAgPHRib2R5PgogICAgICAgICAgICA8dHI+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9Im5vLWNvbCI+MTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9InZhcmlhYmxlLWNvbCI+cGZzPGJyPlt0aW1lLXRvLWV2ZW50XTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9InN0YXRzLWNvbCI+TWVkaWFuIHRpbWU6IDU8YnI+RXZlbnRzOiAxMDAwMDxicj5NaXNzaW5nOiAwICgwJSk8L3RkPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJncmFwaC1jb2wiPjxpbWcgc3JjPSJkYXRhOmltYWdlL3BuZztiYXNlNjQsaVZCT1J3MEtHZ29BQUFBTlNVaEVVZ0FBQUhnQUFBQlFDQU1BQUFEbFJVRzdBQUFDL1ZCTVZFVUFBQUFIQndjSUNBZ0pDUWtLQ2dvTEN3c01EQXdPRGc0UER3OFJFUkVTRWhJVEV4TVVGQlFWRlJVV0ZoWVhGeGNZR0JnWkdSa2FHaG9iR3hzY0hCd2RIUjBnSUNBaElTRWlJaUlqSXlNa0pDUWxKU1VuSnljcEtTa3FLaW91TGk0dkx5OHhNVEV6TXpNME5EUTFOVFUzTnpjNE9EZzZPam84UER3OVBUMCtQajQvUHo5QVFFQkNRa0pEUTBORVJFUkdSa1pJU0VoSlNVbEtTa3BMUzB0TVRFeE5UVTFRVUZCUlVWRlNVbEpWVlZWWVdGaFpXVmxiVzF0Y1hGeGRYVjFnWUdCalkyTmtaR1JsWldWbVptWm5aMmRvYUdocGFXbHJhMnR0YlcxdmIyOXljbkp6YzNOMmRuWjNkM2Q1ZVhsNmVucDdlM3Q4Zkh5QWdJQ0JnWUdDZ29LRGc0T0ZuTmlHaG9hSGg0ZUlpSWlKaVltS2lvcUxpcU9MaTR1TWpJeU5qWTJQajQrUWtKQ1NpbldXbHBhWGw1ZVptWm1hbnEyYm01dWNuSnllbnA2Z29LQ2hvYUdpb3FLam82T2tvYldtcHFhbm1ycW5wNmVvbkx5b3FLaXBxYW1xbTdxcXFxcXJxNnVzcnJDdHBMdXVycTZ2cXNDdnI2K3Z0YzJ3czh5eHNiR3lzckt6czdPMHRMUzJzY1cydHJhM3BMUzN0N2UzdnRTNHBhTzRzc2U0dUxpNXVicTV1OUM1djlXNnVicTdvcHk3dTd1OHZMeTl2YjI5eXVDK3FyUyswZWkvcGJLL3Y3L0FwYkxBckxiQXdNREJ3Y0hCMCtyQytmL0R3OFBFeE1URnJaakd4c2JIc2EvSXlNakp5Y25LeXNyTHk4dk16TXpNejgzTnRLL056YzNPenM3TzBNL1B1YlhQejgvUXU3ZlF6czdRKy8vUisvL1MwdExVMU5UVjFkWFcxdGJXMmZEWHRyL1gxOWZZMk5qWSsvL1orLy9iMjl2Yi9QL2QzZDNmL1AvZzRPRGg0ZUhpemREaTR1TGo0K1BrNU9UbDVlWGwvUC9tenIzbSt2TG41K2ZuL2YvbzBzRG81dWZvNk9qby9mL3A2ZW5xM09IcjYrdnM2dXpzN096cy9mL3Q2dG50L2YvdTd1N3Y3Ky92L3YvdzhQRHcrZi94NmV2eSt2L3kvdi96OC9QeisvLzA5UFQwOWYzMTE2LzE5ZlgyOXZiMzkvZjQrUGo1K2ZuNS92LzUvLy82OHU3Nit2cjYvLy83Ky92ODVlTDg5dkQ4L1B6OTZiNzk3ZXY5L2YzKytmaisvdjcvK083LytmSC8rL1AvL3ZiLy8vOGdQcHAzQUFBQUNYQklXWE1BQUE3REFBQU93d0hIYjZoa0FBQURRVWxFUVZSb2dlM1llVnlMY1J3SDhCRWRsaVpKa3lNNVloYUZFbk1UU1pkYmlsSXlSK1RNa0RzTTVVaU8zRmR5MzNMTENDVlhqdHhuem5JazEwUytMeXZ0c2QvVGFsdjJlMzcvN1B2UG5zK2U1L2Q2Ny9YYmZyL24yWmNGaElxbGd4bURjOU5la0lFbjdGaDVpQWljSWw3MlhCNUN2RDBCa3VPWWdRRyszNWVIZ0M2R0FIT2FNQU4vRzdYd0JwV1NLd0trY3BpQmY3OVNTSGt3V0VnWWdaR1VEd3RDQ2NFK0hvVGdOVHhDY0liK096SXcxTnRBQ1Bid1lRSmVNbVR5S1JvODA0RUplT2VrNlZmbFFTTE8zendlc0xNWmdBRStYNUlIZ1pWZS9xdk5SZ2JnMVpFTHpsTHA3MVNETndNcm1iVlhQTzh1SGQ1bXpRQ01wQUpZYW5LVERBd3RSeENDd3h3SndTL1pqOG5BSUJoTkNBNXBoUjArc0dVYSt1aVRYN2VOczNERG13Wk1PVk1ZQm40MGJsaHh5K1FabHBJZitybmlodmRITHFKMnJqZEhUZVdIaVdhWWJ4U3M1ZUxaaGZicXZPTFB3Z3dqU1FFZTJZd1FuRmsraVF3TTduanZqVVhERjB3eXlNRGdOSmdRSEdzcHhRbC91WGZzZzNJWWVHTnh3cThIOVgxVUJCeGQ3U3RHR0g3ZW9yWk1OMGQ5NUNSdklrYjQydUoxbitRaFJtaU1uQXkzenNFSGo5bXo2aUNWMEttR25OcjR2bVhXcit0UC9pVWFEREdXbWRoZ0pORmhjT3BOQ0U1a0o1Q0JJZEFHMDVKU0JlZlk5aU1Ed3prT25yK09ySS9QZnJ3dkRvWVo1aGV4d09QbXoxMWZMQXdEYXp6RUFaKy9mUHkwUEV6MUxhZnNtcTc4dHhqZzNMU25WQk8xVHhzRFpkZEkyelpJMXo2TTlLdVZUclZNZHFtWm9IVTRSYnlDdWtrVUJRTU00d1JyZVQyclhFNEZ0YXMrUDVFSURGSi9kbmR0L3JyVmhtV1BuZTJOQXJYWDVkUUFCampwWU9xNVcwdlBCaHJCQVBFZVZjeGRSZHFZY2cxaFdSM3UzOWpBM2lzMC9qKzdKRW83ZTZvcVBheG44K3BsT2JZZGZFT1ducmhUc3JsSE9udXBteXRvTURRcE9zaTlOYitxRWF1TWhWVWRPd2RCdTA2ZXZmeUZRcUZJSklxSWt0WGE3ZlNTU0NSWEtGaXhJOUMwY3FXU2ZQaDB5YjY0cUhEUjhDQ2ZIbTdPemgwRkFvRzluYXg0dGVqRjVYSWJVVEF5MVF3VzJrVE5xd0FqTGxJV2Vtam1HcHFoMlZUbGdQSEs0RUx2QkxlUUlIV2tOSm9sRFllaTJZODJJRjZQUGlCY0xUakNDODNaZFdrWHVNU2lXZHdOelZuMEFaMjNxZ1V6VkRwWUIrdGdIYXlEMWE0L21RZkF0aENHaE1vQUFBQUFTVVZPUks1Q1lJST0iIGFsdD0iS00gY3VydmUiPjwvdGQ+CiAgICAgICAgICAgIDwvdHI+CiAgICAgICAgICAgIDx0cj4KICAgICAgICAgICAgICAgIDx0ZCBjbGFzcz0ibm8tY29sIj4yPC90ZD4KICAgICAgICAgICAgICAgIDx0ZCBjbGFzcz0idmFyaWFibGUtY29sIj5vczxicj5bdGltZS10by1ldmVudF08L3RkPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJzdGF0cy1jb2wiPk1lZGlhbiB0aW1lOiAxMi4wOTxicj5FdmVudHM6IDEwMDAwPGJyPk1pc3Npbmc6IDAgKDAlKTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9ImdyYXBoLWNvbCI+PGltZyBzcmM9ImRhdGE6aW1hZ2UvcG5nO2Jhc2U2NCxpVkJPUncwS0dnb0FBQUFOU1VoRVVnQUFBSGdBQUFCUUNBTUFBQURsUlVHN0FBQUM5MUJNVkVVSEJ3Y0pDUWtLQ2dvTEN3c01EQXdORFEwT0RnNFBEdzhSRVJFU0VoSVRFeE1VRkJRV0ZoWVhGeGNZR0JnWkdSa2FHaG9iR3hzY0hCd2RIUjBlSGg0Zkh4OGdJQ0FoSVNFaUlpSWpJeU1rSkNRbEpTVW5KeWNwS1NrcUtpb3JLeXNzTEN3dExTMHVMaTR2THk4d01EQXhNVEV5TWpJek16TTBORFE1T1RrNk9qbzhQRHc5UFQwK1BqNUFRRUJCUVVGQ1FrSkRRME5FUkVSR1JrWkhSMGRLU2twTVRFeE5UVTFQVDA5UlVWRlNVbEpVVkZSVlZWVllXRmhjWEZ4ZFhWMWZYMTlnWUdCaFlXRmlZbUpqWTJObFpXVm1abVpvYUdocmEydHRiVzF4Y1hGeWNuSjBkSFIxZFhWM2QzZDRlSGg1ZVhsOWZYMStmbjUvZjMrQmdZR0Nnb0tEZzRPRWhJU0ZoWVdGbk5pR2hvYUlpSWlKaVltS2lvcUxpcU9Nakl5TmpZMk9qbzZQajQrUWtKQ1JrWkdTaW5XV2xwYVptWm1hbnEyYm01dWNuSnllbnA2Z29LQ2hvYUdqbzZPa29iV2twS1NtcHFhbm1ycW5wNmVvbkx5cW03cXFxcXFzcnJDdHBMdXRyYTJ2cXNDdnI2K3Z0YzJ3c0xDd3M4eXpzN08wdExTMnNjVzJ0cmEzcExTM3Q3ZTN2dFM0cGFPNHNzZTR1TGk1dWJxNXU5QzV2OVc2dWJxNnVycTdvcHk3dTd1OHZMeTl2YjI5eXVDK3FyUyswZWkvcGJLL3Y3L0FwYkxBckxiQXdNREJ3Y0hCMCtyQ3dzTEMrZi9EdzhQRnJaakZ4Y1hHeHNiSHNhL0h4OGZJeU1qSnljbkx5OHZNek16TXo4M050Sy9OemMzTzBNL1B1YlhRdTdmUXpzN1EwTkRRKy8vUjBkSFIrLy9TMHRMVDA5UFUxTlRXMXRiVzJmRFh0ci9YMTlmWSsvL1oyZG5aKy8vYjI5dmIvUC9jM056ZDNkM2UzdDdmMzkvZi9QL2g0ZUhpemREaTR1TGs1T1RsNWVYbC9QL216cjNtNXVibSt2TG41K2ZuL2YvbzBzRG81dWZvNk9qby9mL3EzT0hyNit2czZ1enM3T3pzL2YvdDZ0bnQ3ZTN0L2YvdTd1N3Y3Ky92L3YvdzhQRHcrZi94NmV2eDhmSHkrdi95L3YveisvLzA5UFQwOWYzMTE2LzE5Zlg0K1BqNS92LzUvLy82OHU3Nit2cjYvLy83Ky92ODVlTDg5dkQ4L1B6OTZiNzk3ZXY5L2YzKytmaisvdjcvK083LytmSC8rL1AvL3ZiLy8vOUVNYU5qQUFBQUNYQklXWE1BQUE3REFBQU93d0hIYjZoa0FBQURIMGxFUVZSb2dlM1llVnlMY1J3SDhNblJraFd5OWVnZ09VSkVPUXJKa2J2a0tDSnlGQ0xKRVRsenpwSDdQak5YUkk1YzVVaWFPK1VLdWUvN2pwR1I3eCttN05sK3o1N05ldG52K2Yyenp4OTc3YlBuMmV1OTErLzE3TGM5WHg0UUNzOEljd2JuNTd3Z0E0L2J1ZW9nRVRoVHZQeTVza1FHK1FGa2JPY0dCdmgyVDFsQ09wZ0M3TERuQnY0NmN2NTF1bVdVVlR3NEx1VUUvdlZLclJYQTRjMDVnWkZXQUQ4dGZaOE1ERjdoaE9CcDlRakJ1ZVZPazRHaFl6QWhPSzRXQi9EaW9ST09NMkVaQjJ2TjJ6Vis2aFZsa1lvRmhVOThldUdIQVQ1ZlZCWlB4MktGVCtLcjQ0Zlh4czQ5UTdlL1N3MXk2akIyZUk5NDltME5HQUo4c2NOSW8rRjBJU0VZN0E4UWdydDNKUVFuVTNJeU1OU0lKd1FIK21HRzkyMmR3dmpyVTVoa1c4endwbjZUVHJMQlVEa0JMNnkrWmRZeFZWdjVBTHpYTlc5djdBSjY1M3FUWXFrNmttS0RGMTRobnFHNVZ4ZkVZUnRXR0drSUhJVDF1dFlCSjlrUmdzRUI1MTJVTHJoL0cwTHdMWnkzRkxwZ2FEVVFJL3psenBIMzJ1QkVZUzQrK1BYZzNnKzF3ZUEyQWg4TVAyN1FXNlpQNHhMbzBmVjJNbXp3MVlVYlBpbkw2akJ6eG1IbkdHendtTjFyOXRPTnVkUVFWUjhiL1BQYVkxWFRnR1UyY2JoZ3BHbkFNS3doSWZnakpTRUR3eWduUE4vbGY4Snlsd0ZrWUVnM1Q4VUNmM2oyL1oxT0dBYlZ6Y01CajUwemE2TnVXT2JTR1FkODd0TFJFOG95dWE4WjJ6bDNLUXlETDE1K3poTjZpTnJUcXhUclNXbGw0Z3dQSS9OcTFxVldaTG93MitCd3BuZ2wvU09oRlladU5TOGJHa2FhVmxqZXcvb1lFUmdnVWhCRkJvWWtXODhMUkdCNDYyL3UvNEFFREhESzI2enRJZ050WTBXQ0FiS0Nxd2xhajg0eUJNdzYyZE9WdE5BbS9Jb2VuWVpMenI3OEwxaDlzcGU5eFVLdk4rV2xSZ2UzcUcxbFV0SzZxcnQzbHo1RHdpS2lseWdpU1dEUElha3E5SGFBVEFRYWljb1g2Vk0va2liR2hBZjV0Vy9Yc3BtYklzNU83S2xDcWVKS3c4aFNjeGgwaVBvbklYd0tpYkE0MmlrVEVkcjVsbWdYbUtHOWdvZ1Yxbmdsb3FrVXlUb3J0RXN0TnFQZFBSVHRBVjVvbjFsSlAzZ2VZOXB6c3dIakJGZkd6YXZ2TXJSUERFVDdlUS85WUk1aWhJMndFVGJDUmxqdi9BYXZXbnpTRmNRVVhRQUFBQUJKUlU1RXJrSmdnZz09IiBhbHQ9IktNIGN1cnZlIj48L3RkPgogICAgICAgICAgICA8L3RyPgogICAgICAgICAgICA8dHI+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9Im5vLWNvbCI+MzwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9InZhcmlhYmxlLWNvbCI+cGZzX2V2ZW50PGJyPltldmVudCBpbmRpY2F0b3JdPC90ZD4KICAgICAgICAgICAgICAgIDx0ZCBjbGFzcz0ic3RhdHMtY29sIj4xOiAxMDAwMCAoMTAwJSk8YnI+TWlzc2luZzogMCAoMCUpPC90ZD4KICAgICAgICAgICAgICAgIDx0ZCBjbGFzcz0iZ3JhcGgtY29sIj48aW1nIHNyYz0iZGF0YTppbWFnZS9wbmc7YmFzZTY0LGlWQk9SdzBLR2dvQUFBQU5TVWhFVWdBQUFIZ0FBQUFvQ0FNQUFBQUNOTTRYQUFBQUxWQk1WRVdabVptb3FLaXJxNnV0cmEyd3NMQzJ0cmE1dWJtL3Y3L0l5TWpOemMzVDA5UGYzOS9sNWVYcjYrdi8vLy9UK3NRK0FBQUFDWEJJV1hNQUFBN0RBQUFPd3dISGI2aGtBQUFBU1VsRVFWUlloZTNXdVFHQU1CREV3T1VIUDlkL3VTNURCRklEa3lvRmxSR292amVpUzFoWVdGaFkrSS93OWhLZG1RZFRzUFhCNFBsQmNMK0ZoWVdGaFlXRmFYZzhFTXl3VlF2a1VOcDBIYkVKbVFBQUFBQkpSVTVFcmtKZ2dnPT0iIGFsdD0iYmFycGxvdCIgc3R5bGU9ImhlaWdodDogYXV0bzsgd2lkdGg6IDEyMHB4OyI+PC90ZD4KICAgICAgICAgICAgPC90cj4KICAgICAgICAgICAgPHRyPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJuby1jb2wiPjQ8L3RkPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJ2YXJpYWJsZS1jb2wiPm9zX2V2ZW50PGJyPltldmVudCBpbmRpY2F0b3JdPC90ZD4KICAgICAgICAgICAgICAgIDx0ZCBjbGFzcz0ic3RhdHMtY29sIj4xOiAxMDAwMCAoMTAwJSk8YnI+TWlzc2luZzogMCAoMCUpPC90ZD4KICAgICAgICAgICAgICAgIDx0ZCBjbGFzcz0iZ3JhcGgtY29sIj48aW1nIHNyYz0iZGF0YTppbWFnZS9wbmc7YmFzZTY0LGlWQk9SdzBLR2dvQUFBQU5TVWhFVWdBQUFIZ0FBQUFvQ0FNQUFBQUNOTTRYQUFBQUxWQk1WRVdabVptb3FLaXJxNnV0cmEyd3NMQzJ0cmE1dWJtL3Y3L0l5TWpOemMzVDA5UGYzOS9sNWVYcjYrdi8vLy9UK3NRK0FBQUFDWEJJV1hNQUFBN0RBQUFPd3dISGI2aGtBQUFBU1VsRVFWUlloZTNXdVFHQU1CREV3T1VIUDlkL3VTNURCRklEa3lvRmxSR292amVpUzFoWVdGaFkrSS93OWhLZG1RZFRzUFhCNFBsQmNMK0ZoWVdGaFlXRmFYZzhFTXl3VlF2a1VOcDBIYkVKbVFBQUFBQkpSVTVFcmtKZ2dnPT0iIGFsdD0iYmFycGxvdCIgc3R5bGU9ImhlaWdodDogYXV0bzsgd2lkdGg6IDEyMHB4OyI+PC90ZD4KICAgICAgICAgICAgPC90cj4KICAgICAgICA8L3Rib2R5PgogICAgPC90YWJsZT4KPC9ib2R5Pgo8L2h0bWw+Cg==

If you are not familiar with the `TrialSimulator` framework, you can
generate PFS and OS directly by calling
[`CorrelatedPfsAndOs3()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs3.md):

``` r

dat <- CorrelatedPfsAndOs3(n = 1e6, h01 = .11, h02 = .03, h12 = .10)
head(dat, 2)
#>        pfs        os pfs_event os_event
#> 1 4.263915 12.997581         1        1
#> 2 4.257848  4.257848         1        1

## should be close to 0.6
with(dat, cor(pfs, os))
#> [1] 0.58961

## should be close to 5.0
with(dat, median(pfs))
#> [1] 4.965547

## should be close to 12.0
with(dat, median(os))
#> [1] 12.06319
with(dat, all(pfs <= os))
#> [1] TRUE
```

## Further Discussion

In this vignette, we demonstrate how to derive the transition hazards
from the medians of PFS and OS, along with their Pearson correlation
coefficient. It is important to note that the correlation is computed
based on data simulated from the specified hazard, and therefore can be
substituted by any other measure that is relevant to the simulation
objective.

For instance, one may simulate trial data for two treatment arms, each
defined by their own PFS and OS medians and $`h_{12}`$. Instead of using
the correlation between simulated PFS and OS times, one could compute
the correlation between the $`z`$-statistics from the respective
treatment comparisons of PFS and OS. This alternative approach may be
more appropriate in scenarios where the joint behavior of test
statistics, rather than raw survival times, is of primary interest—such
as in the context of multiple testing or endpoint selection.
