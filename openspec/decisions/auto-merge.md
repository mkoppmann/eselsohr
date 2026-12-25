# Automatic merges

Should GitHub merge a pull request on its own as soon as `gate` is green?

- Off: an agent merges it with `scripts/pull-request.sh merge`, after an event or a scheduled check has told it to look.
- On: the author enables “Allow auto-merge” in the [settings of the repository](https://github.com/mkoppmann/eselsohr/settings), and `scripts/pull-request.sh open` requests the merge right away.

Assumption: off, because only the author may change these settings.
The event that CI has finished doesn’t always arrive, and a pull request with a green `gate` once blocked others for 19 minutes.
The script therefore shows the open pull requests to whoever finds three of them in progress.

Changing it later costs one setting and one line of the script.
Either way, nothing is merged without a green `gate`, and the author reviews afterward.

Relied on by: `scripts/pull-request.sh`.
