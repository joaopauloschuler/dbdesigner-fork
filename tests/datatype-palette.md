# Manual regressions for the Datatypes palette

## Reordering common datatypes

Build with `lazbuild DBDesignerFork.lpi` and open a disposable copy of
`bin/Examples/order.xml`. Use **Datatypes → Common**.

1. Size the palette so the list scrolls. Scroll to the bottom with **GUID**
   visible and **INTEGER** out of view. Drag **GUID** onto **Varchar(45)**.
   The last four rows should be **Varchar(20)**, **GUID**, **Varchar(45)**,
   **Varchar(255)**. Drag **GUID** onto **Varchar(255)** to put it last again.
2. Drag the splitter below the palette down to expose empty space. Drag
   **GUID** onto itself, then into empty space. With **GUID** selected,
   drag from empty space onto **TEXT**. No error should appear. Save and
   reopen the copy. All eleven rows should still be in the original order.
3. Drag **GUID** onto the **groupname** column of **productgroup** in the
   diagram. Only that column should change type. The list should stay intact.

To check repeated and unresolved IDs, insert `<COMMON_DATATYPE ID="36" />`
and `<COMMON_DATATYPE ID="909" />` after the first common datatype in a fresh
copy. Move the last **GUID** onto **Varchar(45)**. Save and check that the
common IDs begin with `5, 36, 909, 8` and end with `33, 36, 34, 35`.

Right-click the last **GUID** and choose **Del from Common Datatypes**.
Save and check that the IDs still begin with `5, 36, 909, 8` and now end
with `33, 34, 35`. On a copy with both **GUID** rows, select **TEXT** in
**Common**, then delete **GUID** via **All Types → Delete Datatype**.
Confirm and save. Common should still include `28` and contain no `36`.

## Saving Common changes on close

1. Press **Ctrl+S** in a copy of `order.xml`. Drag **VARCHAR** above
   **INTEGER** in **Common**. Choose **File → Close All**, then **Cancel**.
   The model should stay open with **VARCHAR** first. Close again, choose
   **Yes** and reopen to verify the order.
2. Repeat separately after removing **VARCHAR** from **Common**, adding
   **DATE** from **All Types**, and confirming **Delete Datatype** for
   **VARCHAR**. Each change should persist after **Yes**. Only deletion
   should change column `417` from datatype `20` to `5`.
3. In a saved copy, switch tabs, drag a row onto itself or an adjacent
   duplicate, and decline **Delete Datatype**. Expect no prompt on close.

## Empty space and datatype selection

1. Open a fresh copy of `order.xml`. In **All Types**, expand **Date and
   Time Types** and select **DATE**. Drag from below the last row onto
   **productgroup.groupname**. Select **DATE** again and repeat from the
   empty space to the right of **DATETIME**. Save after each drag. Column
   `443` should retain `idDatatype="34"`.
2. Drag **DATE** itself onto that column and save. Expect `idDatatype="14"`.
3. On both **All Types** and **Common**, select a datatype and double-click
   below the last row. No editor should open. Double-click a datatype and
   check that its editor opens. Close it, right-click a different datatype
   and choose **Edit Datatype**. The editor should show the second datatype.

## Saving changes to diagram columns

1. Press **Ctrl+S** in a copy of `order.xml`. Drag **Common → VARCHAR** onto
   **productgroup.groupname** and choose **File → Close All**. Answer **Yes**
   to save. Column `443` should have `idDatatype="20"`.
2. Reopen and repeat. The unchanged drop should close without prompting.
   Repeat both steps with **All Types → DATE** (ID `14`).
3. In the saved VARCHAR copy, change only `DatatypeParams` to `(10)` or
   `OPTIONSELECT` to `Value="1"` on column `443`. Repeat step 1. Clearing
   the length or resetting the option to `0` should prompt on close.

## Tab captions and click targets

On GTK2, open a copy of `order.xml` with `ApplicationFontSize` set to 8, 11
and 12 in turn. Repeat at 12 in French (**Commun** and **Tout**).

1. Check that both captions fit inside the tabs, including the bottom of
   the **y** in **All types**. Click the last letter of **All types**, then
   the last letter of **Common**. The tab highlight should follow the
   switch from list to tree and back.
2. Switch again by clicking the padding beside each caption. Click the
   arrow at the right and check that the options menu opens.

## All types tree bounds

Repeat with `ApplicationFontSize` set to 8 and 12 on GTK2.

1. Open a fresh copy of `order.xml` and switch to **Datatypes → All types**.
   All five collapsed groups should be visible, from **Numeric Types** to
   **User defined Types**. Expand the first group with its arrow and select
   **TINYINT**. The parent row should stay below the tabs.
2. Expand **User defined Types** and drag the splitter up to shorten the
   palette. With the tree focused, **End** should reveal the entire **GUID**
   row and **Home** should return to **Numeric Types**. Enlarge the palette
   and switch to **Common** and back. The first row should still be in view
   and the top-right arrow should open the options menu.

## All types parameter hints

1. In a fresh copy of `order.xml`, expand **Numeric Types**. Scroll down
   and back. Check that `FLOAT(pre)` and `FLOAT[(len, dec)]` have distinct
   captions on their own rows. Group names, `BOOL` and `Varchar(45)` should
   stay unchanged, while **String Types** should include `VARCHAR(len)`.
2. Click the closing punctuation on each FLOAT row. The highlight should
   cover the entire caption. Double-click there and check that the editor
   shows the name `FLOAT` with required `precision` on the first row and
   optional `length` and `decimals` on the second.
3. Drag from each suffix onto **productgroup.groupname**, saving after
   each drop. Column `443` should have `idDatatype="7"` then `idDatatype="8"`.
   Both datatype definitions should keep `TypeName="FLOAT"`.
4. In a fresh copy, change `<PARAM Name="precision" />` to
   `<PARAM Name="pr\195\169cision" />`. Expect `FLOAT(pré)` in the tree
   and `précision` in the editor.
