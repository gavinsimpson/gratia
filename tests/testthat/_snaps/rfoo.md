# rtw works with scalar p and phi

    Code
      round(withr::with_seed(seed = 34657, rtw(mu = runif(10, min = 0, max = 10), p = 1.5,
      phi = 1.1)), 4)
    Output
       [1]  6.9078  2.6683  0.4610  0.3540  1.9764 10.4448  8.8035  0.1513  1.1166
      [10]  3.7554

# rtw works with vector p and phi

    Code
      round(withr::with_seed(seed = 34657, rtw(mu = runif(10, min = 0, max = 10), p = runif(
        10, min = 1, max = 2), phi = runif(10, 1, 2))), 4)
    Output
       [1] 11.7690 12.8762  2.2638  2.8407  0.0770  1.2854  8.8786  0.0000  4.8307
      [10]  8.8663

# rtw fails with negative mu

    Code
      rtw(mu = -2, p = 1.1, phi = 1.1)
    Condition
      Error in `rtw()`:
      ! mean 'mu' must be non-negative

# rtw fails with p outside below range

    Code
      rtw(mu = 2, p = 1L, phi = 1.1)
    Condition
      Error in `rtw()`:
      ! 'p' must be in interval (1, 2)

# rtw fails with p outside above range

    Code
      rtw(mu = 2, p = 3L, phi = 1.1)
    Condition
      Error in `rtw()`:
      ! 'p' must be in interval (1, 2)

# rtw fails with phi negative

    Code
      rtw(mu = 2, p = 1.5, phi = -1)
    Condition
      Error in `rtw()`:
      ! scale parameter 'phi' must be positive

