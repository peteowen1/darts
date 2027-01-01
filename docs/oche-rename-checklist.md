# `darts` -> `oche` Rename Checklist (Run After PDC WC 2027 Ends on 3 Jan 2027)

Do **not** rename before 4 Jan 2027 so `refresh-wc2027.yml` and the post-session WC 2027 Sheet/CLV sync run uninterrupted through the Final.

## 1. Pre-flight
- [ ] Verify PDC World Championship 2027 final results are settled in `Live_Results_PnL` Sheet and `darts` `dev` is clean (`git -C C:\dev\darts status`).
- [ ] Check if any active Windows Scheduled Task or `betting` script hardcodes `C:\dev\darts`:
  ```powershell
  git -C C:\dev\betting grep -n -i "dev[/\\]darts"
  Get-ScheduledTask | Where-Object { $_.TaskName -match "darts|wc2027" -or $_.Actions.Arguments -match "darts" }
  ```

## 2. Rename Repo & Local Folder
- [ ] Rename GitHub repo (GitHub auto-redirects old URLs permanently):
  ```powershell
  gh repo rename oche --repo peteowen1/darts --yes
  ```
- [ ] Move local folder & update `origin` remote:
  ```powershell
  Move-Item C:\dev\darts C:\dev\oche
  git -C C:\dev\oche remote set-url origin https://github.com/peteowen1/oche.git
  ```
- [ ] Confirm Swiss 1972 hex logo (`man/figures/logo.png` — already branded `oche`!) renders cleanly at `https://github.com/peteowen1/oche`.

## 3. Update Cross-Repo References
- [ ] Update `C:\dev\ops\config\verses.json` (`path: C:/dev/oche`, `gh_repo: peteowen1/oche`).
- [ ] Update `C:\dev\ECOSYSTEM.md` and any hardcoded `C:\dev\darts` paths in `C:\dev\betting` or Scheduled Tasks.
- [ ] Update `C:\dev\inthegame-blog\.github\workflows\` if any workflow explicitly passes `--repo peteowen1/darts` (GitHub redirects GETs, but explicit `--repo` in `gh release download` is cleaner updated).
