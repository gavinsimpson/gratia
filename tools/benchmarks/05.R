mu <- rep(100, 5000)
measure("5000 Tweedie rows, 100 events per row on average",
  function() rtw(mu, 1.5, .2))
mu <- rep(1, 5000)
measure("5000 Tweedie rows, 1 event per row on average",
  function() rtw(mu, 1.5, 2))
