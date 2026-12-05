---
name: new-command
description: Create a new consult-jj command. Use when the user requests you to write a new command
---

Read docs/rfcs/commands.org and docs/terminology.org.

Skip any of the below steps that were already clear from the user's prompt

1. Clarify how the command should function if called interactively
2. Clarify all supported target types and how the command should function for each
3. Clarify how the command will function with multiple-targets
4. Clarify potential customizable variables the command should have
5. Implement the command only once all of the above points are extremely clear. Search through the repo first to adhere to existing paradigms in the repo.
6. Add a sensible default keybinding for the command in README.org
7. Document hooks and customizable variables for the command in it's docstring **Important** be as brief as possible by noting the names of these. Don't describe what they do -- this should be clear from the variable's docstring
