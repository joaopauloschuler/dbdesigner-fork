# Manual regression for saving edits in Query mode

On Linux, build with `lazbuild DBDesignerFork.lpi`. Create a temporary SQLite
database and launch with a private settings directory.

```sh
scratch=$(mktemp -d)
sqlite3 "$scratch/query.db" <<'SQL'
CREATE TABLE items (id INTEGER PRIMARY KEY, label VARCHAR(20) UNIQUE);
INSERT INTO items VALUES (1, 'one'), (2, 'two');
CREATE TABLE marker (id INTEGER PRIMARY KEY, value INTEGER);
INSERT INTO marker VALUES (1, 0);
SQL
echo "$scratch/query.db"
HOME="$scratch" ./bin/DBDesignerFork
```

Connect to this SQLite file and reverse engineer both tables. In **Display →
Query Mode**, select the pointer tool and double-click `items` to open its
Query Editor window.

1. Change `one` to `saved`. Without leaving the cell or pressing Enter, click
   **Execute SQL Query**. Verify that the refreshed row shows `saved`. Make a
   different edit and switch to `marker` in the table list, then switch back.
   Repeat with a third edit and close just the Query Editor. Reopen `items`
   and confirm the last edit persisted.
2. Set the SQL text to `UPDATE marker SET value = 1`. Change the first row's
   label to `two` to violate the unique constraint. Click **Apply Changes to
   DB**. Expect an error and no success status. Keep the invalid edit.
3. Try **Execute SQL Query**, selecting `marker` in the table list, and closing
   the Query Editor. Each attempt should report the error. After each one,
   check that the window stays open, `items` is selected, the grid still
   shows both rows with `two`, and the SQL text is unchanged.
4. Click **Discard Changes**. Verify that the original values return. Switch
   to `marker` and confirm that its value is still `0`.
5. Switch back to `items`. Start an insert and leave it blank. Click **Apply
   Changes to DB** and check for **No changes to apply.** Repeat with a new
   unique label, execute the query, and confirm the third row is present.
