unit day9;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,  aocPuzzle,LazLogger,ExtCtrls,Graphics,arrayUtils;
type

  { TDayNine}
  TDayNine = class(TAocPuzzle)
  private
  procedure printMap;
  procedure generateMap;
  procedure findConnections;
  function getPrintTimes:int64;
  function connectionCost:int64;
  public
  constructor create(filename:string; paintbox_:TPaintbox = nil);
  procedure runPartOne; override;
  procedure runPartTwo; override;
  end;

implementation

{ TDayNine }

var map: T2DStringArray;

procedure TDayNine.printMap;
var
  col,row:integer;
  line:string;
begin
  for row:=0 to pred(map.rows) do
    begin
    line:='';
    for col:=0 to pred(map.size(row)) do
      line:=line+map[row][col];
    results.Add(line);
    end;
end;

//
procedure TDayNine.generateMap;
var
  row:integer;
begin
  map.clear;
  for row:=0 to pred(puzzleInputLines.size) do
  map.push(puzzleInputLines[row]);
end;

//# is an obstruction; no traces can pass through this tile.
//. is a damaged trace. A trace clearly was supposed to be here, but you can't tell what shape it needs to be.
//| is a vertical trace. It connects to the tiles above and below it.
//- is a horizontal trace. It connects to its left and right.
//The last four types of tiles are all corner-shaped traces:
//
//    F connects to the tile below it and the tile to the right.
//    7 connects to the tile below it and the tile to the left.
//    L connects to the tile above it and the tile to the right.
//    J connects to the tile above it and the tile to the left.
//

procedure TDayNine.findConnections;
const eastClear:TStringArray = ('.','7','J','-');
const westClear: TStringArray = ('.','F','L','-');
const northClear: TStringArray = ('.','F','7','|');
const southClear: TStringArray = ('.','L','J','|');
var
  row,col,changes:integer;
  currentTile,n,s,e,w:string;
  options:TStringArray;
begin
  options:=TStringArray.create;
  //what's above, what's below, what's left, what's right?
  repeat
  changes:=0;
  for row:=0 to pred(map.rows) do
    begin
    for col:=0 to pred(map.size(row))do
      begin
      options.clear;
      currentTile:=map[row][col];
      if (row > 0) then n:=map[row-1][col] else n:='';
      if (row < pred(map.rows)) then s:= map[row+1][col] else s:='';
      if (col > 0) then w:= map[row][col-1] else w:='';
      if (col < pred(map.size(row))) then e:= map[row][col+1] else e:='';

      if (currentTile = '.') then
        begin
        if (northClear.indexOf(n) > -1) and (southClear.indexOf(s) > -1)
           and (n <> '.') and (s <> '.')
           then options.push('|');
        if (westClear.indexOf(w) > -1) and (eastClear.indexOf(e) > -1)
           and (w <> '.') and (e <> '.')
           then options.push('-');
        if (southClear.indexOf(s) > -1) and (westClear.indexOf(w) > -1)
           and (e <> '7') and (e <> '-') and (e <> 'J') and (n <> '|') and (n <> '7') and (n <> 'F')
           then options.push('7');
        if (southClear.indexOf(s) > -1) and (eastClear.indexOf(e) > -1)
           and (w <> 'F') and (w <> '-') and (w <> 'L') and (n <> '|') and (n <> '7') and (n <> 'F')
           then options.push('F');
        if (northClear.indexOf(n) > -1) and (westClear.indexOf(w) > -1)
           and (e <> 'J') and (e <> '7') and (e <> '-') and (s <> '|') and (s <> 'J') and (s <> 'L')
           then options.push('J');
        if (northClear.indexOf(n) > -1) and (eastClear.indexOf(e) > -1)
           and (w <> 'L') and (w <> 'F') and (w <> '-') and (s <> '|') and (s <> 'J') and (s <> 'L')
           then options.push('L');
        results.add('Options for '+col.ToString+':'+row.ToString+' '+options.toString(','));
        if (options.size) = 1 then
          begin
          map[row][col]:=options[0];
          changes:=changes+1;
          end;
        end;
      end;
    end;
  results.add('Changes on this pass '+changes.ToString);
  until changes = 0;
end;

//| takes 2 microseconds to print.
//- takes 3 microseconds to print.
//F takes 5 microseconds to print.
//7 takes 7 microseconds to print.
//L takes 11 microseconds to print.
//J takes 13 microseconds to print.
function TDayNine.getPrintTimes: int64;
const symbols:TStringArray = ('','','|','-','','F','','7','','','','L','','J');
var
  col,row,posFactor:int64;
  currentTile:string;
  acc:int64;
begin
  acc:=0;
  for row:=0 to pred(map.rows) do
    begin
    for col:=0 to pred(map.size(row))do
      begin
      posFactor:= (1 + row + (1000 * col));
      currentTile:=map[row][col];
      acc:=acc + symbols.indexOf(currentTile) * posFactor;
      end;
    end;
  result:=acc;
end;

function TDayNine.connectionCost: int64;
begin
  result:=0;
end;

constructor TDayNine.create(filename:string;paintbox_:TPaintbox);
begin
inherited create(filename,'Day 9',paintbox_);
map:=T2DStringArray.create;
//parent loads the file as a string and converts to string array;
end;

procedure TDayNine.runPartOne;
var
  printTimes:int64;
begin
  results.Clear;
  generateMap;
  findConnections;
  printTimes:=getPrintTimes;
  printMap;
  results.add('total time '+printTimes.ToString);
end;

procedure TDayNine.runPartTwo;
begin
  results.Clear;
end;


end.

                
