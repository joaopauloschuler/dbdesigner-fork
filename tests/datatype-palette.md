# Manual regression for reordering common datatypes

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
