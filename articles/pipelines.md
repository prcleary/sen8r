# Pipelines: the daily refresh and scheduling

For a data pipeline, sen8r runs a **daily full refresh** and writes one
file per table. Results matter most and analyses have no reliable “last
modified” index, so a full refresh is the default; catalog metadata
keeps it fast.

## The refresh

``` r

library(sen8r)
senaite_refresh(dir = "senaite-data", profile = "production-readonly")
```

This extracts samples, results and patients and writes one file per
table, each with an `extracted_at` timestamp. Files are Parquet when the
`nanoparquet` package is installed (CSV otherwise) and are written under
a temporary name then renamed, so a reader never sees a half-written
file. Counts and timings are logged and returned as a summary
data.table.

Use `tables = c("samples", "results")` for a subset, `since = ...` for a
window, and `page_size` to tune paging (the default 1000 keeps a large
refresh to a few thousand requests).

## Service account

Use a dedicated SENAITE account with the fewest privileges that can
still read the data. Any authenticated user can read samples, analyses,
patients and departments; add-on detection probes type endpoints, so no
special group is needed for reading.

## Headless keyring

On Linux the profile password lives in an encrypted file keyring. An
unattended job reads the keyring passphrase from a file only the job’s
account can read:

``` sh
printf '%s' 'the-keyring-passphrase' > ~/.config/sen8r/keyring.passphrase
chmod 600 ~/.config/sen8r/keyring.passphrase
```

Set `SEN8R_KEYRING_PASSPHRASE_FILE` to that path in the job. On Windows
the password is in Credential Manager, so run the job as the user who
saved the profile.

## Windows Task Scheduler

1.  **Create Task** (not “Basic Task”).
2.  **General:** run whether the user is logged on or not; leave *Do not
    store password* unticked so the task can read Credential Manager.
3.  **Triggers:** daily, e.g. 02:00.
4.  **Actions:** start `Rscript.exe` with
    `-e "sen8r::senaite_refresh(dir = 'C:/senaite-data', profile = 'production-readonly')"`.
5.  **Settings:** stop after an hour; do not start a second instance.

## Linux: cron

``` cron
0 2 * * * SEN8R_KEYRING_PASSPHRASE_FILE=/home/sen8r/.config/sen8r/keyring.passphrase /usr/bin/Rscript -e "sen8r::senaite_refresh(dir='/srv/senaite-data', profile='production-readonly')" >> /var/log/sen8r-refresh.log 2>&1
```

## Linux: systemd timer

`/etc/systemd/system/sen8r-refresh.service`:

``` ini
[Unit]
Description=sen8r daily refresh
[Service]
Type=oneshot
User=sen8r
Environment=SEN8R_KEYRING_PASSPHRASE_FILE=/home/sen8r/.config/sen8r/keyring.passphrase
ExecStart=/usr/bin/Rscript -e "sen8r::senaite_refresh(dir='/srv/senaite-data', profile='production-readonly')"
```

`/etc/systemd/system/sen8r-refresh.timer`:

``` ini
[Unit]
Description=Run the sen8r refresh daily
[Timer]
OnCalendar=*-*-* 02:00:00
Persistent=true
[Install]
WantedBy=timers.target
```

``` sh
sudo systemctl daemon-reload
sudo systemctl enable --now sen8r-refresh.timer
journalctl -u sen8r-refresh.service
```

## Failure handling

A failed run never leaves a half-written file (temporary name + rename).
Keep the previous run’s files or snapshot the directory before
overwriting. The refresh logs rows and seconds per table, so a stalled
or empty extract is visible.
