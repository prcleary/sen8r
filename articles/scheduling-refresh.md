# Scheduling the daily refresh

## Scheduling the daily refresh

[`senaite_refresh()`](https://prcleary.github.io/sen8r/reference/senaite_refresh.md)
runs a full extraction and writes one Parquet file per table. Schedule
it once a day on the machine that holds the sen8r profile.

``` r

library(sen8r)
senaite_refresh(
  dir = "C:/senaite-data",          # or /srv/senaite-data
  profile = "production-readonly",
  tables = c("samples", "results", "patients")
)
```

The profile must already exist on that machine (run
[`senaite_set_profile()`](https://prcleary.github.io/sen8r/reference/senaite_set_profile.md)
interactively once, as the same user the job runs as). Use an account
with the fewest privileges that can still read the data.

### Keyring passphrase for unattended jobs

On Linux the profile’s password lives in an encrypted file keyring. An
unattended job cannot type the keyring passphrase, so it reads it from a
file that only the job’s account can read:

``` sh
# once, as the job user
printf '%s' 'the-keyring-passphrase' > ~/.config/sen8r/keyring.passphrase
chmod 600 ~/.config/sen8r/keyring.passphrase
```

Then set `SEN8R_KEYRING_PASSPHRASE_FILE` to that path in the job. On
Windows the password is in Credential Manager, so run the job as the
user who saved the profile.

### Windows Task Scheduler

1.  Task Scheduler → **Create Task** (not “Basic Task”).
2.  **General:** run whether the user is logged on or not; leave *Do not
    store password* **unticked**, so the task can read Credential
    Manager.
3.  **Triggers:** daily, e.g. 02:00.
4.  **Actions:** start `Rscript.exe` with arguments
    `-e "sen8r::senaite_refresh(dir = 'C:/senaite-data', profile = 'production-readonly')"`
    and the library path set if needed (`R_LIBS_USER`).
5.  **Settings:** stop the task if it runs longer than an hour, and do
    not start a second instance.

Test it with **Run** and check the task’s last result and the log.

### Linux: cron

``` cron
# m h dom mon dow  command
0 2 * * *  SEN8R_KEYRING_PASSPHRASE_FILE=/home/sen8r/.config/sen8r/keyring.passphrase /usr/bin/Rscript -e "sen8r::senaite_refresh(dir = '/srv/senaite-data', profile = 'production-readonly')" >> /var/log/sen8r-refresh.log 2>&1
```

### Linux: systemd timer

`/etc/systemd/system/sen8r-refresh.service`:

``` ini
[Unit]
Description=sen8r daily refresh

[Service]
Type=oneshot
User=sen8r
Environment=SEN8R_KEYRING_PASSPHRASE_FILE=/home/sen8r/.config/sen8r/keyring.passphrase
ExecStart=/usr/bin/Rscript -e "sen8r::senaite_refresh(dir = '/srv/senaite-data', profile = 'production-readonly')"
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
systemctl list-timers sen8r-refresh.timer
journalctl -u sen8r-refresh.service
```

### Checking the output

Each run logs a row per table (rows, seconds, path). The files are
written under a temporary name and renamed, so a reader never sees a
half-written file. Keep a few days of the previous run, or snapshot the
directory, before overwriting.
