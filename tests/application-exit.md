# Manual regression for exiting with unsaved models

On Linux, build with `lazbuild DBDesignerFork.lpi` and launch from the repository
root with `HOME="$(mktemp -d)" ./bin/DBDesignerFork`. Use only scratch models.

1. Add a table to the first model and leave it unsaved.
2. Choose **File → New**, save the second model as `second.xml` in a temporary
   directory, then add a table to it.
3. Choose **File → New** again and leave the third model blank and active.
4. Choose **File → Exit**. Only the two changed models should need confirmation.
   The first prompt should identify `second.xml`. Choose **No**, then press
   **Escape** at the prompt for the first model. Check that the **Windows**
   menu still lists all three models and both tables are intact.
5. Close the main window. Choose **Yes** for `second.xml`, then **Yes** for the
   first model. Cancel **Save As**. All three models should remain open.
6. Exit again. Only the first model should prompt. Choose **No** and verify
   that the application exits. Reopen `second.xml` and check its table was saved.
