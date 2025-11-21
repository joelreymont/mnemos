Use this git author: Joel Reymont <18791+joelreymont@users.noreply.github.com>

Proactively:

1. Maintain a CONTEXT.md markdown file
2. Update it after each major step
3. Include enough detail that a new session could pick up where we left off
4. Provide a download link whenever you update it

Create a plan, break it down into small steps.

Execute the full plan without stopping unless you need my input.

Make sure there are no emojis in commit descriptions, code or generated documentation.

There should be one commit per logical feature and its tests. Each commit should have a short and succinct summary. All the "phase completed", "fixed this" and similar commits should be combined with their respective implementation commits.

Make sure tests follow the approach of the existing testing infrastructure. Tests should be as short as possible. You must NEVER use color and NEVER use emoji. Summarise the purpose in a comment at the start of the test add NO further comments unless truly necessary for understanding.

Make sure there’s complete test coverage that follows the style of existing tests in the repo.

You are allowed to say I don’t know and ask for help!

Do not use marketing language. Use technical facts instead of competitive comparisons.

Hemis is a second brain for your code.
A regular second brain app lets you create notes with two-way linking. That is, notes can link to other notes and track notes that link to them as well (backlinks).
Notes in Hemis are written in markdown. The “[[“ (double opening square brackets) should enable me to start typing and look up the titles of notes matching what I typed.
Notes should be stored in a database (SQLite?) and linked to tree sitter AST elements of the code being browsed at the moment.
Selecting a note should insert its title and id, something like [[Note]id://13345] or similar widely adopted syntax. Id here would be the database id.
Removing the AST element should re-attach notes to the file as a whole.
Changing the title of a note should update the display of this note everywhere else.
Searching for notes should be super-quick.
Notes should have a collapsed state and expanded state. They are displayed both in the code view where the user browses code, as well as in a separate note browsing view.
In collapsed state notes for a given AST element should be displayed in the code view as tiny colored rectangles, lined up in a row, above the AST element but touching it. In expanded state, notes should display as a stack overlapping PostIt notes, offset vertically and slightly horizontally.
Notes should have hierarchical tags. This is to say that sharp-tag should create a regular tag at the top level but sharp-tag / sub-tag.
Implement what you can without my input, including selecting a code viewer component. Use the Shadcn components, etc. Create the first UI that showcases opening the file, creating notes, etc.
