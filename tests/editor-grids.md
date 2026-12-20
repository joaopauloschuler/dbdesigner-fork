# Manual regression for editor grids

## Table Editor

Build with `lazbuild DBDesignerFork.lpi`. Open `bin/Examples/order.xml` in
Design mode and double-click `productgroup`. Discard the test changes when
closing the editor. Start each numbered check with a fresh editor unless
the step says otherwise.

1. Drag the right edge of **Column Name** wider, then narrower. Repeat on
   **DataType**, releasing over the second row's **AI** cell. Only the width
   should change. Check that the selected row, flags and names stay unchanged
   and that no editor opens.
2. Drag from the middle of a heading, the blank append row, and empty space
   below or to the right of the grid cells onto a populated row. Try dropping
   on **NN** and **AI** too. No column should move, change, or be created,
   and no exception should appear. Dragging a real row to any of these
   empty areas or the header should also leave the table unchanged.
3. Drag `groupname` by its name onto the first row's **AI** cell. It should
   move to row 1 with **AI** still on `idproductgroup`. Drag it back onto
   the second name. Press Enter without clicking and verify the editor
   opens on `groupname` in row 2. Press Enter again to finish. Repeat
   with drops over the key icon, **NN** and an option. No flag should toggle.
4. Click **AI** on `groupname` and verify the check mark moves. Click the
   first name and Shift-click the second to select both. Double-click the
   blank name cell and enter a new name. Press Enter and check that one
   column was added and a new blank row remains.
5. On the **Indices** page, select **PRIMARY**. Drag `groupname` by its
   name onto the first name to move it. Drag it twice to the index's column
   list and verify it appears once. Reorder the two entries within the list.
   Right-click `groupname` in the grid, choose **Set Datatype** and select
   **TINYINT**. Check that the type changes and the old length disappears.
   The modal Table Editor blocks dragging from the palette on GTK2.
6. Drag a name onto **AI** in its own row. The flags and order should stay
   unchanged. Hold Ctrl+Shift and drag one name onto another row's **AI**
   cell. Only the destination datatype and its parameters should change.
7. Open the linked `News` table. Resize a heading, drag one name onto
   another and right-click a populated row. **Set Datatype** should be
   disabled. Widths should remain adjustable and the read-only table's
   order, datatypes and flags should stay unchanged.
8. Reopen `productgroup`. Widen the window and check that **Column Name**
   and **Comments** grow. Return to the minimum window width, narrow
   **Comments**, then widen **Column Name** until **Comments** is offscreen.
   Scroll horizontally to **Comments** and back. Change just the window
   height, then widen the window until all fields fit. Both manual widths
   should hold. Drag the **DataType** divider past its left edge and check
   that the field stays visible and can be widened again.
9. Reopen `productgroup`. Edit **Comments** and resize the window while
   typing. The editor should follow the cell and retain the text. Widen
   **Column Name** until **Comments** is offscreen. Select a name, press End
   then Enter and check that the editor opens over **Comments**.
10. Widen **DataType** and check that its dropdown fills the cell. Widen
    **Column Name** until **DataType** is offscreen. Add a name on the blank
    row and press Enter. The dropdown should appear on the new row under
    **DataType**, even after resizing the window.
11. Open `onlinecustomer`. Edit the first name, wheel over another cell until
    the first row scrolls away, then scroll back. The unfinished text should
    return in the same cell. Scroll it away again and click another row.
    Only the original row should change. Repeat with **DataType**.
12. Reopen `productgroup`. Edit **Default Value** on `groupname` and press
    Down twice. The editor should stay in that cell without an exception.
    Press Up then Down and check that the value was saved. Repeat with
    **Comments**. Tab from that comment should open the blank **Column Name**
    cell, as should Down while editing the name `groupname`.
13. In `forumpost`, edit the first **Column Name** and press Down then Up.
    The editor should skip the three foreign keys on the way to `title`
    and back. In **Comments**, Down should move just one row.
14. Reopen `productgroup`. Select the blank append row and right-click it.
    Both **Move Row** commands should be disabled. Right-click `groupname`
    directly and choose **Move Row up**. It should stay selected in row 1.
    Right-click it again, check that **Move Row up** is disabled, then
    choose **Move Row down**. Check that `groupname` is selected in row 2
    and cannot move farther down. Both commands should be disabled on
    every row of the linked `News` table.
15. Select `idproductgroup`, click **NN** on `groupname`, then press Enter
    and rename it. Only the second row should change. Repeat starting in
    the first row's **DataType**, **Default Value** or **Comments**, clicking
    **AI**, the datatype icon or **BINARY** in row 2. Enter should always
    edit the second name. If the first cell still had an edit in progress,
    its text should stay in row 1. Reopen `productgroup`, select both names
    with Shift, then click **NN** on row 2. Only `groupname` should remain
    selected. Right-click it and verify that **Move Row up** works.
16. Type `newcolumn` in the blank name cell. Without pressing Enter, click
    `groupname`. No editor should remain open. Press Enter, rename it and
    press Enter again. Check that row 2 was renamed and `newcolumn` is the
    only added column. Edit its **DataType**, type `TINYINT` and click the
    second name. The type should stick and Enter should edit row 2 again.
17. Add a name with Enter. Type `TINYINT` and press Enter again. The editors
    should advance from the new name to its **DataType** and then to the
    next blank name. Repeat with Tab in place of Enter.
18. Select `idproductgroup`. Tab should visit **DataType**, **Default Value**
    and **Comments** in order. Shift+Tab should retrace those steps to the
    name, then wrap to **Comments** on the same row. Tab from there should
    select `groupname`. Repeat with Enter before each Tab or Shift+Tab to
    edit the cell. Type a default and a comment and check that each key
    saves the edit and moves just once. Select `idproductgroup` again, then
    press Shift+Down, Shift+Tab and Tab. Only the blank name cell should
    be selected and open for editing.
19. Select the first **DataType**, press Shift+Down to select both rows,
    then press Enter and Tab. Only the blank name cell should be selected.
    Press Enter and Delete. Both columns should remain. Repeat from the
    first **Column Name** with Down in place of Tab. Check that Shift+Up
    then selects the blank row and `groupname` only.
20. In a disposable copy of `order.xml`, enable **BINARY** on
    `productgroup.groupname`. Open **DataType** with Enter and press Tab
    without typing. Repeat by clicking another row instead of pressing Tab.
    **BINARY** should stay checked both times. Repeat on `forumpost.title`.
    Apply and save the copy. In the XML, column 443 should retain
    `idDatatype="34"` and empty `DatatypeParams`, while column 1189 should
    retain `idDatatype="20"` and `DatatypeParams="(45)"`. Select just the
    digits in the type of `title`, replace them with 72 and check that
    **BINARY** stays on. Clear **BINARY** on `groupname` and type `TINYINT`
    for its type. The length should disappear and **UNSIGNED** should be on.
21. In `productgroup`, click the last **L** of **ZEROFILL** on
    `idproductgroup`. Only **ZEROFILL** should turn on. Click its checkbox
    to turn it off. Click the gap between **UNSIGNED** and the **ZEROFILL**
    checkbox. Neither flag should change. Widen **Column Name**, scroll
    horizontally until both flags are visible and repeat.

## Relation Editor

1. In `order.xml`, double-click `CartRel`. Check that `idonlinecustomer`
   is fully visible in both name columns and **Comment** fills the rest.
   Drag each header divider. Only widths should change.
2. Open a relation with a 50-character source key and a long destination
   name. Hover over the clipped source to see its full name. Check that
   the source stays fixed and read-only as you scroll horizontally and
   edit **Dest. Name** and **Comment**. Repeat with enough keys to show
   the vertical scrollbar. The caret should stay visible when you press
   End while editing the destination.
3. Drag the source divider past the right edge, then drag each divider
   past its left edge. Check that each can be dragged back and both
   editable cells remain reachable. Select **Comment**, cancel and open
   `CartRel` again. The grid should start on the first **Dest. Name** cell.
