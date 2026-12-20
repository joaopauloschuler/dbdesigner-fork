# Manual regression for the database connection tree

On Linux, build with `lazbuild DBDesignerFork.lpi`. Start with two dummy
profiles in a temporary home directory. No database server is needed.

```sh
scratch=$(mktemp -d)
mkdir "$scratch/.DBDesigner4"
cat > "$scratch/.DBDesigner4/DBConn.ini" <<'INI'
[DBConn]
DBConnName1=Alpha
DBConnName2=Beta
[Alpha]
DriverName=MySQL
[Beta]
DriverName=SQLite
INI
HOME="$scratch" ./bin/DBDesignerFork
```

1. Choose **Database → Connect to Database**. Check that **All Connections**
   shows both profiles and **MySQL** has one open folder icon.
2. Click **My**, then **Q**, then **L** in **MySQL**, selecting **All
   Connections** between clicks. Each click should show only **Alpha** and
   highlight the whole label evenly, including the final two letters.
3. Select **SQLite** and verify that only **Beta** appears. Click empty space
   well to the right of **MySQL**. The selection and list should stay unchanged.
4. Collapse and expand **MySQL** with its arrow. Check that its folder icon
   closes and reopens and the host icons return. Press Escape to cancel.
