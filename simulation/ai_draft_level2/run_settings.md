# Level 2 run settings

| Item | Value |
| --- | --- |
| Date | 2026-12-27, 12:20:57 to 12:21:43 MST |
| Model requested | claude-opus-5-6 |
| Model reported for the reply | claude-opus-5-6 |
| Other model use reported | claude-haiku-4-5-20251001, 19 output tokens, a side call by the tool |
| Tool | Claude Code 2.1.228, print mode |
| Session | New, empty folder, not saved |
| Options | --safe-mode, --tools "", --strict-mcp-config, --disable-slash-commands, --no-session-persistence |
| System prompt | You are a helpful assistant. |
| Effort and other model settings | Tool defaults |
| Times sent | 1 |
| Input | full_input.md, SHA-256 55ac93e54436d3b4f1d1652df4fb17e958b6a6bc7bf94c1516205ebd5f690d4d |
| Difference from Level 3 input | SAP sections removed, nothing else |
| Code | draft_code.R, SHA-256 061baae672a72b8eaaaeaa643d8b0b16247e2980b6fb593da063a8005d0e7484, run once, unchanged, no repairs |
| Data | adsl.xpt, local only, not sent to the model |
| Checker version | commit 36c62e3, frozen, same as Level 3 |

## Notes

- System prompt: the same neutral line as Level 3. It replaced the default tool prompt.
- Side call: Claude Code again reported a small call to Claude Haiku 4.5. Its purpose is not known.
