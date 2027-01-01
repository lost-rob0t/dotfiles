% starintel-backup Home Manager module: mirror, rolling snapshot, and
% monthly share .recycle cleanup. Verified 2027-01-01 on
% feat/share-recycle-cleanup.

owner('nix/home-manager/mods/starintel-backup.nix',
      'mirrors ~/starintel, writes rolling snapshots to share Backups/, and clears share .recycle monthly').

option(starintelBackup, recycleSchedule, '*-*-01 04:00:00').

systemd_unit(starintel-recycle-cleanup, timer,
             'monthly OnCalendar from starintelBackup.recycleSchedule, Persistent=true').
systemd_unit(starintel-recycle-cleanup, service,
             'oneshot, CIFS mount guard, flock, find -delete contents of share .recycle, TimeoutStartSec=1h').

guards(starintel_recycle_cleanup,
       ['mountGuard requires findmnt fstype cifs/smb3 before deleting',
        'flock -n prevents overlap',
        'find -mindepth 1 -maxdepth 1 -delete preserves the .recycle directory itself',
        'cleanup stays disabled on profiles that do not enable starintelBackup']).

incident(smb_share_recycle_full_2027_01_01,
         'share was 99 percent full (22GB free); .recycle/Backups held 963GiB of retired hourly starintel snapshots').
resolution(smb_share_recycle_full_2027_01_01,
           'cleared share .recycle and installed monthly starintel-recycle-cleanup timer').

share_backup_check(starintel-recycle-cleanup, 'tests/starintel-recycle-cleanup.nix wired into flake checks').
