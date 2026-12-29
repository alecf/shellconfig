# Agent rules

These rules apply only to work on the `alecf/shellconfig` repository. The
install script checks this repository out into `$HOME`, so tools may also load
this file while you work on other projects. Ignore it there.

## Code review before every pull request

Before you open a pull request, run `/code-review` on the branch's diff in a
fresh subagent, one that has not seen the work being reviewed. Fix what it
finds, or say in the pull request description why you did not.
