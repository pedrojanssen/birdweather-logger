# Compatibility entry point: use the daily archive, never rewrite the frozen master.
status <- system2("python3", "scripts/archive_detections.py")
if (status != 0L) stop("BirdWeather archive update failed")
