# Agent guidance

- Main package code is in `HighPT/`.
- Follow surrounding Wolfram Language formatting and existing test conventions.
- Run scripts from the repository root and load this checkout with `Get["HighPT/Kernel/init.m"]`.
- Run at most one agent-launched Wolfram kernel at a time, and ensure it exits when the automated run finishes. The user's notebook kernel and Wolfram's internal helper kernel may remain running alongside it; their presence does not require additional approval to run tests.
- Distinguish kernels by their parent process and command-line arguments, not just the number of `WolframKernel` processes. The front end normally launches both a notebook evaluator and a helper kernel; the helper typically uses `-sandbox -pacletreadonly -noinit` and a `playerpass` license file.
- Never terminate the user's kernels or the front end's helper kernel. If kernel startup or licensing fails, report the problem rather than terminating other kernels.
