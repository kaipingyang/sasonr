# TRUE without the capability fails loud

    Code
      ide_feature_on("markers", fake_caps(ide = "vscode", markers = FALSE))
    Condition
      Error in `sasonr_abort()`:
      ! sasonr.markers = TRUE (option or environment variable SASONR_MARKERS) needs a Markers pane (rstudioapi::sourceMarkers()), which this R session (vscode) does not offer. Unset it to use the feature only where it is available.

