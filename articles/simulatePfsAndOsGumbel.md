# Simulate Correlated Progression-Free Survival and Overall Survival Using a Gumbel Copula

Progression-free survival (PFS) and overall survival (OS) are common
time-to-event endpoints in oncology trials. Because progression or death
defines a PFS event, simulated trial data should always satisfy
$`\mbox{PFS} \leq \mbox{OS}`$. At the same time, the two endpoints are
often highly correlated, so independent marginal simulation is usually
not appropriate.

This vignette describes the copula-based generator implemented in
[`TrialSimulator::CorrelatedPfsAndOs2()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs2.md).
The function is intended for simulation settings where the user wants to
specify three interpretable quantities:

- the marginal median PFS,
- the marginal median OS,
- Kendall’s tau between the observed, uncensored PFS and OS times.

The method uses a Gumbel survival copula for a latent time to
progression (TTP) and OS, and then defines

``` math
\mbox{PFS} = \min(\mbox{TTP}, \mbox{OS}).
```

This construction guarantees $`\mbox{PFS} \leq \mbox{OS}`$ for every
simulated patient. It also keeps both marginal PFS and OS exponential,
so the inputs can be specified directly through their medians.

This is a useful distinction from the illness-death model in
[`TrialSimulator::CorrelatedPfsAndOs3()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs3.md).
The illness-death model gives a clinically interpretable transition
structure, but OS generated from that model can have a time-varying
hazard ratio between treatment arms. Therefore, if OS will be analyzed
using a proportional hazards Cox model and the simulation should be
consistent with that analysis model, the copula-based method described
here is often more appropriate.

## Model

Let $`X`$ denote latent TTP and let $`Y`$ denote OS. The model assumes
exponential marginal survival functions

``` math
\Pr(X > x) = \exp(-\lambda_X x), \qquad
\Pr(Y > y) = \exp(-\lambda_Y y),
```

and a Gumbel–Hougaard survival copula

``` math
\Pr(X > x, Y > y)
=
\exp\left[
-\left\{(\lambda_X x)^\theta + (\lambda_Y y)^\theta\right\}^{1/\theta}
\right],
\qquad \theta \geq 1.
```

The observed PFS time is

``` math
P = \min(X, Y).
```

Under this model, OS is exponential with rate $`\lambda_Y`$. PFS is also
exponential, with survival function

``` math
\Pr(P > t)
=
\Pr(X > t, Y > t)
=
\exp\left[
-\left\{(\lambda_X^\theta + \lambda_Y^\theta)t^\theta\right\}^{1/\theta}
\right]
=
\exp(-\lambda_P t),
```

where

``` math
\lambda_P = \left(\lambda_X^\theta + \lambda_Y^\theta\right)^{1/\theta}.
```

Therefore, if the target medians are $`m_P`$ for PFS and $`m_Y`$ for OS,

``` math
\lambda_P = \frac{\log(2)}{m_P},
\qquad
\lambda_Y = \frac{\log(2)}{m_Y}.
```

For a candidate value of $`\theta`$, the latent TTP rate is then

``` math
\lambda_X =
\left(\lambda_P^\theta - \lambda_Y^\theta\right)^{1/\theta}.
```

This requires $`m_P < m_Y`$, as expected for PFS and OS.

## Choosing the Copula Parameter

For the Gumbel copula, Kendall’s tau between latent TTP and OS is

``` math
\tau(X,Y) = 1 - \frac{1}{\theta}.
```

However,
[`CorrelatedPfsAndOs2()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs2.md)
asks for Kendall’s tau between the observed, uncensored endpoints
$`P=\min(X,Y)`$ and $`Y`$, not between latent TTP and OS. These are not
the same quantity. The formula below is derived in the appendix. Under
the model above,

``` math
\tau(P,Y)
=
1 - \frac{1}{\theta}
\left[
1 - \left(\frac{m_P}{m_Y}\right)^\theta
\right].
```

Equivalently, writing $`\tau_X = \tau(X,Y)`$ and
$`\theta = 1/(1-\tau_X)`$,

``` math
\tau(P,Y)
=
1 -
(1-\tau_X)
\left[
1 -
\left(\frac{m_P}{m_Y}\right)^{1/(1-\tau_X)}
\right].
```

[`CorrelatedPfsAndOs2()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs2.md)
solves this equation numerically for the latent Kendall’s tau
$`\tau_X`$, converts it to $`\theta`$, and then simulates from the
Gumbel copula.

For any finite $`\theta`$, $`\tau(P,Y)`$ is larger than $`\tau(X,Y)`$:

``` math
\tau(P,Y)-\tau(X,Y)
=
\frac{1}{\theta}
\left(\frac{m_P}{m_Y}\right)^\theta
> 0.
```

Intuitively, even if latent TTP and OS have a weaker association,
observed PFS contains deaths by construction, which increases the
association between observed PFS and OS.

The requested value of $`\tau(P,Y)`$ has a lower bound. When
$`\theta=1`$, TTP and OS are independent, but PFS still contains OS
deaths through the definition $`P=\min(X,Y)`$. In this limiting case,

``` math
\tau(P,Y) = \frac{m_P}{m_Y}.
```

Thus, for fixed medians $`m_P`$ and $`m_Y`$,
[`CorrelatedPfsAndOs2()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs2.md)
can only target

``` math
\frac{m_P}{m_Y} \leq \tau(P,Y) < 1.
```

If the requested Kendall’s tau is too small for the two medians, the
function stops with an error.

## Example

Suppose we want to simulate PFS with median 5 months and OS with median
11 months, targeting Kendall’s tau of 0.6 between observed, uncensored
PFS and OS times.

``` r

pfs_and_os <- endpoint(name = c('pfs', 'os'),
                       type = c('tte', 'tte'),
                       generator = CorrelatedPfsAndOs2,
                       median_pfs = 5,
                       median_os = 11,
                       kendall = 0.6,
                       pfs_name = 'pfs',
                       os_name = 'os')

pfs_and_os
```

CjwhRE9DVFlQRSBodG1sPgo8aHRtbD4KPGhlYWQ+CiAgICA8bWV0YSBjaGFyc2V0PSJVVEYtOCI+CiAgICA8dGl0bGU+RW5kcG9pbnRzICgyKTwvdGl0bGU+CiAgICA8c3R5bGU+CiAgICAgICAgYm9keSB7CiAgICAgICAgICAgIGZvbnQtZmFtaWx5OiBBcmlhbCwgc2Fucy1zZXJpZjsKICAgICAgICAgICAgbWFyZ2luOiAyMHB4OwogICAgICAgICAgICBiYWNrZ3JvdW5kLWNvbG9yOiB3aGl0ZTsKICAgICAgICAgICAgZGlzcGxheTogZmxleDsKICAgICAgICAgICAgZmxleC1kaXJlY3Rpb246IGNvbHVtbjsKICAgICAgICAgICAgYWxpZ24taXRlbXM6IGNlbnRlcjsKICAgICAgICB9CiAgICAgICAgaDEgewogICAgICAgICAgICBjb2xvcjogYmxhY2s7CiAgICAgICAgICAgIHRleHQtYWxpZ246IGNlbnRlcjsKICAgICAgICAgICAgbWFyZ2luLWJvdHRvbTogMjBweDsKICAgICAgICAgICAgZm9udC1zaXplOiAyMHB4OwogICAgICAgIH0KICAgICAgICAuc3VidGl0bGUgewogICAgICAgICAgICB0ZXh0LWFsaWduOiBjZW50ZXI7CiAgICAgICAgICAgIGNvbG9yOiAjNjY2OwogICAgICAgICAgICBtYXJnaW4tYm90dG9tOiAyMHB4OwogICAgICAgICAgICBmb250LXNpemU6IDE2cHg7CiAgICAgICAgfQogICAgICAgIHRhYmxlIHsKICAgICAgICAgICAgYm9yZGVyLWNvbGxhcHNlOiBjb2xsYXBzZTsKICAgICAgICAgICAgZm9udC1zaXplOiAxNHB4OwogICAgICAgICAgICBib3JkZXI6IDFweCBzb2xpZCAjOTk5OwogICAgICAgICAgICB3aWR0aDogYXV0bzsKICAgICAgICAgICAgbWFyZ2luOiAwIGF1dG87CiAgICAgICAgfQogICAgICAgIHRoIHsKICAgICAgICAgICAgYmFja2dyb3VuZC1jb2xvcjogI2YwZjBmMDsKICAgICAgICAgICAgY29sb3I6IGJsYWNrOwogICAgICAgICAgICBwYWRkaW5nOiAxMHB4OwogICAgICAgICAgICB0ZXh0LWFsaWduOiBsZWZ0OwogICAgICAgICAgICBmb250LXdlaWdodDogbm9ybWFsOwogICAgICAgICAgICBib3JkZXI6IDFweCBzb2xpZCAjOTk5OwogICAgICAgICAgICB3aGl0ZS1zcGFjZTogbm93cmFwOwogICAgICAgICAgICBmb250LXNpemU6IDE0cHg7CiAgICAgICAgfQogICAgICAgIHRkIHsKICAgICAgICAgICAgcGFkZGluZzogMTBweDsKICAgICAgICAgICAgYm9yZGVyOiAxcHggc29saWQgIzk5OTsKICAgICAgICAgICAgdmVydGljYWwtYWxpZ246IHRvcDsKICAgICAgICAgICAgbGluZS1oZWlnaHQ6IDEuNDsKICAgICAgICAgICAgZm9udC1zaXplOiAxNHB4OwogICAgICAgIH0KICAgICAgICAubm8tY29sIHsKICAgICAgICAgICAgdGV4dC1hbGlnbjogY2VudGVyOwogICAgICAgICAgICB3aGl0ZS1zcGFjZTogbm93cmFwOwogICAgICAgIH0KICAgICAgICAudmFyaWFibGUtY29sIHsKICAgICAgICAgICAgd2hpdGUtc3BhY2U6IG5vd3JhcDsKICAgICAgICB9CiAgICAgICAgLnN0YXRzLWNvbCB7CiAgICAgICAgfQogICAgICAgIC5mcmVxcy1jb2wgewogICAgICAgICAgICBsaW5lLWhlaWdodDogMjBweDsKICAgICAgICB9CiAgICAgICAgLmdyYXBoLWNvbCB7CiAgICAgICAgICAgIHRleHQtYWxpZ246IGNlbnRlcjsKICAgICAgICAgICAgd2hpdGUtc3BhY2U6IG5vd3JhcDsKICAgICAgICAgICAgdmVydGljYWwtYWxpZ246IHRvcDsKICAgICAgICB9CiAgICAgICAgaW1nIHsKICAgICAgICAgICAgZGlzcGxheTogYmxvY2s7CiAgICAgICAgICAgIG1hcmdpbjogMCBhdXRvOwogICAgICAgICAgICB2ZXJ0aWNhbC1hbGlnbjogdG9wOwogICAgICAgIH0KICAgIDwvc3R5bGU+CjwvaGVhZD4KPGJvZHk+CiAgICA8aDE+RW5kcG9pbnRzICgyKTwvaDE+CiAgICA8ZGl2IGNsYXNzPSJzdWJ0aXRsZSIgc3R5bGU9InRleHQtYWxpZ246IGxlZnQ7Ij4KICAgICAgICBwZnMsIG9zPGJyPgogICAgPC9kaXY+CgogICAgPHRhYmxlPgogICAgICAgIDx0aGVhZD4KICAgICAgICAgICAgPHRyPgogICAgICAgICAgICAgICAgPHRoIGNsYXNzPSJuby1jb2wiPk5vPC90aD4KICAgICAgICAgICAgICAgIDx0aCBjbGFzcz0idmFyaWFibGUtY29sIj5WYXJpYWJsZTwvdGg+CiAgICAgICAgICAgICAgICA8dGggY2xhc3M9InN0YXRzLWNvbCI+U3RhdHMgLyBGcmVxczwvdGg+CiAgICAgICAgICAgICAgICA8dGggY2xhc3M9ImdyYXBoLWNvbCI+R3JhcGg8L3RoPgogICAgICAgICAgICA8L3RyPgogICAgICAgIDwvdGhlYWQ+CiAgICAgICAgPHRib2R5PgogICAgICAgICAgICA8dHI+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9Im5vLWNvbCI+MTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9InZhcmlhYmxlLWNvbCI+cGZzPGJyPlt0aW1lLXRvLWV2ZW50XTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9InN0YXRzLWNvbCI+TWVkaWFuIHRpbWU6IDUuMTxicj5FdmVudHM6IDEwMDAwPGJyPk1pc3Npbmc6IDAgKDAlKTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9ImdyYXBoLWNvbCI+PGltZyBzcmM9ImRhdGE6aW1hZ2UvcG5nO2Jhc2U2NCxpVkJPUncwS0dnb0FBQUFOU1VoRVVnQUFBSGdBQUFCUUNBTUFBQURsUlVHN0FBQUMzRkJNVkVVQkFRRUdCZ1lIQndjSUNBZ0pDUWtLQ2dvTURBd05EUTBPRGc0UER3OFJFUkVTRWhJVEV4TVVGQlFWRlJVV0ZoWVhGeGNZR0JnWkdSa2FHaG9iR3hzY0hCd2RIUjBlSGg0Zkh4OGdJQ0FpSWlJakl5TWxKU1VuSnljb0tDZ3BLU2txS2lvckt5c3NMQ3d0TFMwdUxpNHZMeTh3TURBek16TTBORFExTlRVNE9EZzlQVDFBUUVCQ1FrSkRRME5FUkVSRlJVVkdSa1pIUjBkSVNFaEtTa3BMUzB0TVRFeFJVVkZTVWxKVFUxTlZWVlZXVmxaWFYxZFlXRmhjWEZ4ZVhsNWdZR0JqWTJOa1pHUm1abVpwYVdscWFtcHJhMnRzYkd4dGJXMXdjSEJ5Y25KMWRYVjNkM2Q1ZVhsN2UzdC9mMytBZ0lDQmdZR0RnNE9GaFlXRm5OaUdob2FIaDRlSWlJaUppWW1MaXFPTGk0dU1qSXlOalkyUGo0K1JrWkdTaW5XU2twS1RrNU9VbEpTV2xwYVptWm1hbnEyY25KeWRuWjJlbnA2Zm41K2dvS0Nob2FHam82T2tvYldubXJxb25MeW9xS2lwcWFtcW03cXFxcXFycTZ1c3JyQ3RwTHV1cnE2dnFzQ3ZyNit2dGMyd3M4eXlzckt6czdPMHRMUzJzY1czcExTM3Q3ZTN2dFM0cGFPNHNzZTR1TGk1dWJtNXVicTV1OUM1djlXNnVicTZ1cnE3b3B5N3U3dTh2THk5eXVDK3FyUyswZWkvcGJLL3Y3L0FwYkxBckxiQjArckMrZi9FeE1URnJaakd4c2JIc2EvSHg4Zkt5c3JMeTh2TXpNek16ODNOdEsvT3pzN08wTS9QdWJYUHo4L1F1N2ZRenM3USsvL1IwZEhSKy8vUzB0TFQwOVBWMWRYVzF0YlcyZkRYdHIvWDE5ZlkrLy9aMmRuWisvL2IyOXZiL1AvZDNkM2UzdDdmL1AvZzRPRGl6ZERpNHVMazVPVGw1ZVhsL1AvbXpyM201dWJtK3ZMbjUrZm4vZi9vMHNEbzV1Zm82T2pvL2YvcTNPSHE2dXJyNit2czZ1enMvZi90NnRudC9mL3Y3Ky92L3YvdytmL3g2ZXZ4OGZIeTh2THkrdi95L3YveisvLzA5UFQwOWYzMTE2LzE5ZlgyOXZiMzkvZjQrUGo1K2ZuNS92LzUvLy82OHU3Nit2cjYvLy83Ky92ODVlTDg5dkQ4L1B6OTZiNzk3ZXY5L2YzKytmaisvdjcvK083LytmSC8rL1AvL3ZiLy8vOHhGRXZEQUFBQUNYQklXWE1BQUE3REFBQU93d0hIYjZoa0FBQURQa2xFUVZSb2dlM1krVnRNVVJnSDhKc1lVcU5WQ0ttMFVDbVNVQ21NRXFVVUNRbVRrYVZReG00czE1WXQrNUlzRVNFUzJVcEloQ3paczB0aFpFdmsvUWZNVlBjMlo1clNrODQ5djh6M2w1bnZjKzd6ZktiejlKdzU4MUpBS0pRYTVnd3V6MzlGQnA1OWNOc0pJbkFPdmZrbFU2S0MvUUN5RTdpQkFYNDhZa3FZdHhZQTdjUU4vSDNHMmp0c3l6WUV1TTh2NHdUKzgwYWh5V0hvbU00SmpMUUt1UDhVUXJCSVFBaE9zaVlFUzNudnljRFFaVDhoMkN1Y0Mzamo1SGxubGVCb1Z5N2dRM01YMzJSS0JxMG5mN25YaW9NalJMYlZYNjR4eGRXeWFjV3JaVElIOE03WVZaZllWcm5WNERPZUEvZ0l2ZUtCTWl6dXl3R010Q280VjU4UURLYXBoR0RmVVlUZ09IdENzRlEzand3TW5oSFk0V043RjZGWG40cElITEhEZThZc3VGZ1RMdGE5amh0V1BETHR0Sm93YndjS2NjTkhZOWV4SjllN05BUG03UWJjLzlmVUZucFpqYk5hRnFuK1Zjd3cwcXBoR0RTT0VCemZtUkFNNXZHRVlLRUhJYmhBSjVjTURENkJXT0d2RDA5L1ZBMm5HMGx4d204bmpIeWlHZ2FuS0p3dy9MckxIcGxEWFhpS2E1dE1TekRDdDliditzeVU3U0krc3RodEVrWjQ1dUVkeDltR2JqV2NOQ3JFQi8rKy9iUzZLY0hnTmh3ZmpEUmxPSXQvZ1F3TW9UMEl3Vkx6YVdSZ1NPVm5rb0ZockYweEh2alRpNThmNm9KTFhmQU1nYWhaSzVmdnJndUc1eFpZN2lMVTVSdG56ak5sNFdodEZZOWNNY1l4Y2FQSzg1K3hROVFnanhhcW5qbG5HSU1CUnViVnFyWmFsaFNqeHI5bFV6bjBWdlpMb2pZWXNpeUdsRFkyakxUYVlIamMwemFGQ0F5bFV3M2NHM1djWEY5WWR2a0w1YnVua1lBQlhvZTBjbDVEQWdZb2pEQnI3eXNwNEI2V0pUSEF2cG41Z01oVC8zc0RWVG5aKzBkS0RvUzdkOUEwYy9ZS2pLU1RzNHNhQ0N0Tzl2SVM2ajlaSzBxV0NQMDl1bHNaYVBEYTJqajBjaE40Ky9tSHlETlJKSW9SaThWMG5EejdFcXVTbEZFWjl0Y0pNaEZ3YnRlNkFaKzlJRE14YmttMFNCZ1M1Q2ZQWUlIQVZSWW5SM2xzYmFwaWJWSVpCeFpHdHByRG9FTlVlY0phbWlEUlJLdU9IbExiOE5EbDVzWkkxZGRXV3E2R2EzeVU2WDB5a0dpa0k5VXpBS2xMTzZGUFc4MUg2b2grNkRKVlZqdThlaGphdTM1RGF2QWNwR2IxUnA5MlIrL0RrZ0IwMmFhT3Y1aWpxR0UxckliVnNCcXVkLzRDc1dRbzdoNm84RUlBQUFBQVNVVk9SSzVDWUlJPSIgYWx0PSJLTSBjdXJ2ZSI+PC90ZD4KICAgICAgICAgICAgPC90cj4KICAgICAgICAgICAgPHRyPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJuby1jb2wiPjI8L3RkPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJ2YXJpYWJsZS1jb2wiPm9zPGJyPlt0aW1lLXRvLWV2ZW50XTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9InN0YXRzLWNvbCI+TWVkaWFuIHRpbWU6IDEwLjk1PGJyPkV2ZW50czogMTAwMDA8YnI+TWlzc2luZzogMCAoMCUpPC90ZD4KICAgICAgICAgICAgICAgIDx0ZCBjbGFzcz0iZ3JhcGgtY29sIj48aW1nIHNyYz0iZGF0YTppbWFnZS9wbmc7YmFzZTY0LGlWQk9SdzBLR2dvQUFBQU5TVWhFVWdBQUFIZ0FBQUJRQ0FNQUFBRGxSVUc3QUFBQzRsQk1WRVVIQndjSkNRa0tDZ29NREF3TkRRME9EZzRQRHc4UkVSRVNFaElURXhNVUZCUVZGUlVXRmhZWEZ4Y1lHQmdaR1JrYUdob2NIQndlSGg0Z0lDQWhJU0VpSWlJakl5TWtKQ1FuSnljb0tDZ3BLU2tyS3lzc0xDd3RMUzB1TGk0dkx5OHdNREF4TVRFek16TTBORFExTlRVM056YzVPVGs3T3pzOFBEdzlQVDArUGo1QVFFQkJRVUZEUTBORVJFUkZSVVZLU2twTFMwdE1URXhQVDA5UVVGQlJVVkZTVWxKVlZWVldWbFpYVjFkY1hGeGRYVjFmWDE5Z1lHQmtaR1JsWldWbVptWnBhV2xyYTJ0c2JHeHVibTV2YjI5d2NIQnhjWEZ5Y25KMmRuWjNkM2Q1ZVhsNmVucDdlM3Q4Zkh4K2ZuNS9mMytBZ0lDQmdZR0Nnb0tEZzRPRWhJU0ZoWVdGbk5pR2hvYUlpSWlKaVltTGlxT0xpNHVNakl5TmpZMk9qbzZQajQrU2luV1NrcEtWbFpXWW1KaVptWm1hbnEyZW5wNmZuNStnb0tDaG9hR2pvNk9rb2JXa3BLU2xwYVdubXJxbnA2ZW9uTHlvcUtpcHFhbXFtN3FxcXFxc3JLeXNyckN0cEx1dHJhMnVycTZ2cXNDdnI2K3Z0YzJ3czh5enM3TzF0Ylcyc2NXM3BMUzN0N2UzdnRTNHBhTzRzc2U0dUxpNXVibTV1YnE1dTlDNXY5VzZ1YnE2dXJxN29weTd1N3U5eXVDK3FyUyt2cjYrMGVpL3BiSy92Ny9BcGJMQXJMYkJ3Y0hCMCtyQytmL0V4TVRGclpqRnhjWEd4c2JIc2EvSXlNakp5Y25LeXNyTHk4dk16TXpNejgzTnRLL056YzNPME0vUHViWFB6OC9RdTdmUXpzN1ErLy9SMGRIUisvL1MwdExUMDlQVTFOVFcxdGJXMmZEWHRyL1gxOWZZKy8vWisvL2EydHJiL1AvYzNOemQzZDNlM3Q3ZjM5L2YvUC9oNGVIaXpkRGw1ZVhsL1AvbXpyM201dWJtK3ZMbjUrZm4vZi9vMHNEbzV1Zm82T2pvL2YvcDZlbnEzT0hzNnV6cy9mL3Q2dG50N2UzdC9mL3U3dTd2L3YvdzhQRHcrZi94NmV2eDhmSHkrdi95L3YvejgvUHorLy8wOVBUMDlmMzExNi8xOWZYMzkvZjUrZm41L3YvNS8vLzY4dTc2K3ZyNi8vLzg1ZUw4OXZEOC9Qejk2Yjc5N2V2OS9mMysrZmorL3Y3LytPNy8rZkgvKy9QLy92Yi8vLy9jU0VnTEFBQUFDWEJJV1hNQUFBN0RBQUFPd3dISGI2aGtBQUFEQlVsRVFWUm9nZTNZZVZSTVVSd0g4SXBxMEVSbExERzJoRVJTTVhZUlJjcWVKVXlEQnNrYVdhTVlTOW15YnhGbEQ4bVdiWkJFU0xKa1QvYWRNZVQzdjk3SmV6TjNlaTl6anU2OS84ejNuemZmdWVlZXozdjNqenZ6cmhsUWlwa0pKZ1lYNWIyZ0E4L2N0L0VZRlRoTHRmWTVXOEtIK1FOa0pwS0JBYjQvWUl1aXV4VkFkR3N5OExkSksyNXpMYk1hZ0ZwQ0J2NzlVcTh4c0taaUFSRVlhUXdNalpNb3daM0hVNExsZnBUZzFhMG93Um4ybEdDdDZENEplTTI0T1dkUUdGelhrNEQzejE1NGd5MXFsWmk1K01sSndBQ2ZyN0pGVnMrY3VVUzBKd0Z2aVZ0Mm1Xc2xTNTFlbXdSOFNMWGtyZ0dzRWVVVGdKRldBb05iUENXNDN3QktjQ3lCdllzWGZtVDlsUTRNMGxSS2NMZXgrT0VqdXhhZ2YzMll6SkRoaDNlTW1IKytGSndyMW1DSDliZE1GeXQyNWFVcDJPSERjU3U1bmV2MXlhcC9QL21HWUlmWHFSWVo3dFhGbWV1RkhVWWFCK2RYK2tnSGhtWmJLY0dCQXluQlNYVW93VkFyalJJYzBCOHovT1hlcWZkOGNGb056UENyMFVNZjhzSFFBTys3bXhuOHZNTnRtYjA4S3VoR2h2amloVyt1MnZhSkxadVVsWFVqR2JadnNjSlREMjQreWpYOXBRYjN5VmpoWDdjZTZ4b0NxK3ByY2NKSVEyQ3Rjd1FkR0dLbEdCKzVMQmljWWlqQnM1endQWEtac05aNUlqNzR3N01mNzRSZ1NMYkp3UVpQWDdwNHV5QU1BVzJ3d1ZldW56N0xscWhna2NId203b1RjTUZGZVUrNFE5VEJIU3dOeDFPcm5NQUVJK2ZWcFpZYUlGeVNpd2ZPVW0zZ2ZpVDRZQWh5dklBRlJob2ZES0cyeVhSZ2lMWUpLZi8zWldOZ3VOU2k0VzRxTU1BVU85bHhLakFVeW0wNkpaVG56bTBzWFB3NkZlUm83UldhWG00d3o4bWVZTExETzlxTFhIMUdSYVU4L1g5WS8yUXZKOUgybnhPdXhTdDZla2d0TEJ5YWVIcjNIalI4akZJWkdSa1pGYzhrWVM5UHpxbVJaSE93L29tQXU0T2RzVGRjZUhIblBHVndYMzhmNzY0eW1jelRqVW5UUmp5cEtVSFNrb09ScFNZWTlCQ1ZpY0phSWhoTE84R2g2dWJDMDhUdGVPQlMzNFMxVlF2R0pVeHdhSTlJZUZwZ0QyUGc1WDJFMTZmTEFjR2hndWJDMDZhTk5BWW1GQk5zZ2syd0NUYkJSdWNQNWZOOVdzZVludFlBQUFBQVNVVk9SSzVDWUlJPSIgYWx0PSJLTSBjdXJ2ZSI+PC90ZD4KICAgICAgICAgICAgPC90cj4KICAgICAgICAgICAgPHRyPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJuby1jb2wiPjM8L3RkPgogICAgICAgICAgICAgICAgPHRkIGNsYXNzPSJ2YXJpYWJsZS1jb2wiPnBmc19ldmVudDxicj5bZXZlbnQgaW5kaWNhdG9yXTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9InN0YXRzLWNvbCI+MTogMTAwMDAgKDEwMCUpPGJyPk1pc3Npbmc6IDAgKDAlKTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9ImdyYXBoLWNvbCI+PGltZyBzcmM9ImRhdGE6aW1hZ2UvcG5nO2Jhc2U2NCxpVkJPUncwS0dnb0FBQUFOU1VoRVVnQUFBSGdBQUFBb0NBTUFBQUFDTk00WEFBQUFMVkJNVkVXWm1abW9xS2lycTZ1dHJhMndzTEMydHJhNXVibS92Ny9JeU1qTnpjM1QwOVBmMzkvbDVlWHI2K3YvLy8vVCtzUStBQUFBQ1hCSVdYTUFBQTdEQUFBT3d3SEhiNmhrQUFBQVNVbEVRVlJZaGUzV3VRR0FNQkRFd09VSFA5ZC91UzVEQkZJRGt5b0ZsUkdvdmplaVMxaFlXRmhZK0kvdzloS2RtUWRUc1BYQjRQbEJjTCtGaFlXRmhZV0ZhWGc4RU15d1ZRdmtVTnAwSGJFSm1RQUFBQUJKUlU1RXJrSmdnZz09IiBhbHQ9ImJhcnBsb3QiIHN0eWxlPSJoZWlnaHQ6IGF1dG87IHdpZHRoOiAxMjBweDsiPjwvdGQ+CiAgICAgICAgICAgIDwvdHI+CiAgICAgICAgICAgIDx0cj4KICAgICAgICAgICAgICAgIDx0ZCBjbGFzcz0ibm8tY29sIj40PC90ZD4KICAgICAgICAgICAgICAgIDx0ZCBjbGFzcz0idmFyaWFibGUtY29sIj5vc19ldmVudDxicj5bZXZlbnQgaW5kaWNhdG9yXTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9InN0YXRzLWNvbCI+MTogMTAwMDAgKDEwMCUpPGJyPk1pc3Npbmc6IDAgKDAlKTwvdGQ+CiAgICAgICAgICAgICAgICA8dGQgY2xhc3M9ImdyYXBoLWNvbCI+PGltZyBzcmM9ImRhdGE6aW1hZ2UvcG5nO2Jhc2U2NCxpVkJPUncwS0dnb0FBQUFOU1VoRVVnQUFBSGdBQUFBb0NBTUFBQUFDTk00WEFBQUFMVkJNVkVXWm1abW9xS2lycTZ1dHJhMndzTEMydHJhNXVibS92Ny9JeU1qTnpjM1QwOVBmMzkvbDVlWHI2K3YvLy8vVCtzUStBQUFBQ1hCSVdYTUFBQTdEQUFBT3d3SEhiNmhrQUFBQVNVbEVRVlJZaGUzV3VRR0FNQkRFd09VSFA5ZC91UzVEQkZJRGt5b0ZsUkdvdmplaVMxaFlXRmhZK0kvdzloS2RtUWRUc1BYQjRQbEJjTCtGaFlXRmhZV0ZhWGc4RU15d1ZRdmtVTnAwSGJFSm1RQUFBQUJKUlU1RXJrSmdnZz09IiBhbHQ9ImJhcnBsb3QiIHN0eWxlPSJoZWlnaHQ6IGF1dG87IHdpZHRoOiAxMjBweDsiPjwvdGQ+CiAgICAgICAgICAgIDwvdHI+CiAgICAgICAgPC90Ym9keT4KICAgIDwvdGFibGU+CjwvYm9keT4KPC9odG1sPgo=

For verification only, we can call the generator directly. This is not
the recommended way to use `TrialSimulator` for simulation studies; in
practice, the generator should usually be supplied to
[`endpoint()`](https://zhangh12.github.io/TrialSimulator/reference/endpoint.md)
and used inside the trial simulation workflow. Direct calls are helpful
here because they let us check the marginal medians, the observed
Kendall’s tau, and the ordering $`\mbox{PFS} \leq \mbox{OS}`$ before
adding enrollment, censoring, treatment arms, and analyses.

``` r

set.seed(123)
dat <- CorrelatedPfsAndOs2(n = 10000,
                           median_pfs = 5,
                           median_os = 11,
                           kendall = 0.6)

head(dat, 2)
#>        pfs       os pfs_event os_event
#> 1 2.744789 19.37430         1        1
#> 2 5.342269 25.04203         1        1
```

The simulation should approximately recover the requested medians and
Kendall’s tau between observed, uncensored PFS and OS times.

``` r

with(dat, median(pfs))
#> [1] 5.102113
with(dat, median(os))
#> [1] 11.28231
with(dat, cor(pfs, os, method = 'kendall'))
#> [1] 0.5954657
with(dat, all(pfs <= os))
#> [1] TRUE
```

Because this generator returns event indicators equal to 1 for both
endpoints, censoring and staggered enrollment should be handled by the
broader trial simulation workflow rather than by this endpoint
generator.

## Practical Guidance

This generator is most useful when the simulation objective is to
specify marginal PFS and OS medians and a rank-based association between
the two observed endpoints. Kendall’s tau is often more stable and
interpretable than Pearson correlation for skewed time-to-event
variables, and it is directly connected to the Gumbel copula parameter.

There are still modeling assumptions to keep in mind:

- PFS and OS are both marginally exponential.
- Dependence is induced through a Gumbel survival copula on latent TTP
  and OS.
- The Gumbel copula only allows non-negative dependence.
- The requested Kendall’s tau is for observed PFS and OS event times
  before censoring is applied.
- The attainable Kendall’s tau between observed PFS and OS is
  constrained by the PFS/OS median ratio.

For simulations that require transition-specific hazards or a
mechanistic disease process, the illness-death model implemented in
[`TrialSimulator::CorrelatedPfsAndOs3()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs3.md)
may be more appropriate. For simulations where the main requirement is a
direct medians-plus-Kendall’s-tau specification, especially when OS will
be analyzed under a proportional hazards Cox model,
[`CorrelatedPfsAndOs2()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs2.md)
provides a compact alternative.

## Appendix: Kendall’s Tau for Observed PFS and OS

This appendix gives the derivation behind the formula used in
[`CorrelatedPfsAndOs2()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs2.md).

Let $`X`$ and $`Y`$ be nonnegative random variables with exponential
margins

``` math
X \sim \operatorname{Exp}(\lambda_X),
\qquad
Y \sim \operatorname{Exp}(\lambda_Y),
```

and joint survival function

``` math
S_{X,Y}(x,y)
=
\Pr(X>x, Y>y)
=
\exp\left[
-\left\{(\lambda_X x)^\theta + (\lambda_Y y)^\theta\right\}^{1/\theta}
\right],
\qquad \theta \ge 1.
```

Define $`P=\min(X,Y)`$. We want Kendall’s tau between $`P`$ and $`Y`$.

Standardize the margins by setting

``` math
A=\lambda_X X, \qquad B=\lambda_Y Y.
```

Then the joint survival function of $`(A,B)`$ is

``` math
\Pr(A>a, B>b)
=
\exp\left\{-(a^\theta+b^\theta)^{1/\theta}\right\}.
```

Use the polar-type transformation

``` math
R=(A^\theta+B^\theta)^{1/\theta},
\qquad
W=\frac{A^\theta}{A^\theta+B^\theta}.
```

A Jacobian calculation gives the joint density

``` math
f_{R,W}(r,w)=\frac{1}{\theta} e^{-r}(r+\theta-1),
\qquad r>0,\; 0<w<1.
```

Thus, $`R`$ and $`W`$ are independent and
$`W \sim \operatorname{Unif}(0,1)`$. The inverse transformation is

``` math
A = R W^{1/\theta},
\qquad
B = R(1-W)^{1/\theta}.
```

Let

``` math
a=\lambda_X^\theta,
\qquad
b=\lambda_Y^\theta,
\qquad
c=\frac{a}{a+b},
\qquad
d=\frac{b}{a+b}.
```

The event $`X \le Y`$ is equivalent to $`W \le c`$:

``` math
X \le Y
\iff
\frac{A}{\lambda_X} \le \frac{B}{\lambda_Y}
\iff
W \le c,
```

so

``` math
P=
\begin{cases}
X, & W \le c,\\
Y, & W > c.
\end{cases}
```

Using the survival-copula representation of Kendall’s tau,

``` math
\tau(P,Y)=4E\{S_{P,Y}(P,Y)\}-1.
```

When $`W \le c`$, $`P=X`$ and

``` math
S_{P,Y}(P,Y)=S_{X,Y}(X,Y)=e^{-R}.
```

When $`W>c`$, $`P=Y`$. Since

``` math
S_{P,Y}(y,y)=\Pr(P>y,Y>y)=\Pr(X>y,Y>y),
```

we have, using $`Y=B/\lambda_Y=R(1-W)^{1/\theta}/\lambda_Y`$,

``` math
S_{P,Y}(Y,Y)
=
\exp\left[
-R\left(\frac{1-W}{d}\right)^{1/\theta}
\right].
```

Therefore,

``` math
E\{S_{P,Y}(P,Y)\}
=
E\{e^{-R}\mathbf 1(W\le c)\}
+
E\left[
e^{-R((1-W)/d)^{1/\theta}}
\mathbf 1(W>c)
\right].
```

By independence of $`R`$ and $`W`$,

``` math
E\{S_{P,Y}(P,Y)\}
=
cL_R(1)
+
\int_c^1
L_R\left\{\left(\frac{1-w}{d}\right)^{1/\theta}\right\}
dw,
```

where $`L_R(s)=E(e^{-sR})`$. From the density of $`R`$,

``` math
L_R(s)
=
\frac{1}{\theta}
\int_0^\infty e^{-(1+s)r}(r+\theta-1)\,dr
=
\frac{\theta+(\theta-1)s}{\theta(1+s)^2}.
```

In particular,

``` math
L_R(1)=\frac{2\theta-1}{4\theta}.
```

For the integral term, use the substitution

``` math
t=\left(\frac{1-w}{d}\right)^{1/\theta},
\qquad
dw=-d\theta t^{\theta-1}dt.
```

Then

``` math
\int_c^1
L_R\left\{\left(\frac{1-w}{d}\right)^{1/\theta}\right\}
dw
=
d\theta\int_0^1 t^{\theta-1}L_R(t)\,dt.
```

Substituting $`L_R(t)`$ gives

``` math
d\int_0^1
\frac{\theta t^{\theta-1}+(\theta-1)t^\theta}{(1+t)^2}
dt.
```

Because

``` math
\frac{d}{dt}\left(\frac{t^\theta}{1+t}\right)
=
\frac{\theta t^{\theta-1}+(\theta-1)t^\theta}{(1+t)^2},
```

the integral is

``` math
d\left[\frac{t^\theta}{1+t}\right]_0^1
=
\frac{d}{2}.
```

Thus,

``` math
E\{S_{P,Y}(P,Y)\}
=
c\frac{2\theta-1}{4\theta}+\frac{d}{2}
=
\frac{2\theta-1+d}{4\theta},
```

using $`c+d=1`$. Finally,

``` math
\tau(P,Y)
=
4E\{S_{P,Y}(P,Y)\}-1
=
\frac{\theta-1+d}{\theta}
=
1-\frac{1}{\theta}
\left(
\frac{\lambda_X^\theta}{\lambda_X^\theta+\lambda_Y^\theta}
\right).
```

Since $`P`$ has rate

``` math
\lambda_P =
\left(\lambda_X^\theta+\lambda_Y^\theta\right)^{1/\theta},
```

this can also be written as

``` math
\tau(P,Y)
=
1-\frac{1}{\theta}
\left(
\frac{\lambda_X^\theta}{\lambda_P^\theta}
\right)
=
1-\frac{1}{\theta}
\left[
1-\left(\frac{\lambda_Y}{\lambda_P}\right)^\theta
\right].
```

Because $`\lambda_Y/\lambda_P = m_P/m_Y`$, the formula used by
[`CorrelatedPfsAndOs2()`](https://zhangh12.github.io/TrialSimulator/reference/CorrelatedPfsAndOs2.md)
is

``` math
\tau(P,Y)
=
1-\frac{1}{\theta}
\left[
1-\left(\frac{m_P}{m_Y}\right)^\theta
\right].
```
