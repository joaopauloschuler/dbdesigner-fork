unit SQLScriptUtils;

//----------------------------------------------------------------------------------------------------------------------
//
// This file is part of DBDesigner Fork which is forked from DBDesigner 4.
//
// DBDesigner Fork is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.
//
// DBDesigner Fork is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with DBDesigner Fork; if not, write to the Free Software
// Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA
//
//----------------------------------------------------------------------------------------------------------------------

{$I DBDesigner4.inc}

interface

// Pass a trimmed line and carry ClosingDelimiter from one line to the next.
// False marks a standalone --, // or MySQL # comment outside a quote or block.
function ScanSQLScriptLine(const Line: string; var ClosingDelimiter: string;
  IsMySQL: Boolean = False): Boolean;

implementation

// Track only whether the end of the line is inside quotes or a block
// comment. A doubled quote closes and immediately reopens the literal.
function ScanSQLScriptLine(const Line: string; var ClosingDelimiter: string;
  IsMySQL: Boolean): Boolean;
var i: Integer;
begin
  Result:=(ClosingDelimiter<>'') or
    ((Copy(Line, 1, 2)<>'//') and (Copy(Line, 1, 2)<>'--') and
    not (IsMySQL and (Copy(Line, 1, 1)='#')));
  if not Result then
    Exit;

  i:=1;
  while i<=Length(Line) do
  begin
    if ClosingDelimiter<>'' then
    begin
      // MySQL's default SQL mode permits backslash escapes in strings.
      if IsMySQL and (Line[i]='\') and (ClosingDelimiter[1] in ['''', '"']) then
        Inc(i)
      else if (Line[i]=ClosingDelimiter[1]) and
        (Copy(Line, i, Length(ClosingDelimiter))=ClosingDelimiter) then
      begin
        Inc(i, Length(ClosingDelimiter)-1);
        ClosingDelimiter:='';
      end;
    end
    else
      case Line[i] of
        '''', '"', '`': ClosingDelimiter:=Line[i];
        '[': ClosingDelimiter:=']';
        '#': if IsMySQL then Break;
        '-': if Copy(Line, i, 2)='--' then Break;
        '/': if Copy(Line, i, 2)='/*' then
          begin
            ClosingDelimiter:='*/';
            Inc(i);
          end;
      end;
    Inc(i);
  end;
end;

end.
