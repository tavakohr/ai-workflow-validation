# Level 3 run settings

| Item | Value |
| --- | --- |
| Date | 2026-12-27, 12:15:12 to 12:15:58 MST |
| Model requested | claude-opus-5-6 |
| Model reported for the reply | claude-opus-5-6 |
| Other model use reported | claude-haiku-4-5-20251001, 19 output tokens, a side call by the tool |
| Tool | Claude Code 2.1.228, print mode |
| Session | New, empty folder, not saved |
| Options | --safe-mode, --tools "", --strict-mcp-config, --disable-slash-commands, --no-session-persistence |
| System prompt | You are a helpful assistant. |
| Effort and other model settings | Tool defaults |
| Times sent | 1 |
| Input | full_input.md, SHA-256 7e9cbbfb512906de9e23c3a13d4e28ac92b2820629259ce1c14c2b1cfc1fc77a |
| Code | draft_code.R, SHA-256 6b7cd5b72dce2915a490cb10dc5c5a9a406eaa3d90d169ce63d3e7f48aff8dcb, run once, unchanged, no repairs |
| Data | adsl.xpt, local only, not sent to the model |
| Checker version | commit 36c62e3 |

## Notes

- System prompt: the one neutral line above replaced the default tool prompt. It was not part of the approved input pack.
- Side call: Claude Code reported a small call to Claude Haiku 4.5. Its purpose is not known. The draft reply came from Claude Opus 5.6.
- Row order: the checker does not test row order. The draft put the population line before the title, as in the shell. The spec lists the title first.
- Checker freeze: the checker stays at commit 36c62e3 until Day 4 is done, so both runs use the same checker. A row order check comes after that.
