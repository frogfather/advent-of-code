unit day3;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,  aocPuzzle,LazLogger,ExtCtrls,Graphics,arrayUtils,math;
type

  { TDayThree}
  TDayThree = class(TAocPuzzle)
  private
  procedure populateGrid;
  procedure runPuzzle(partOne:Boolean = true);
  function squareCount(col_,row_:integer;partOne:boolean = true):integer;
  function getMaxGridSpace(col_,row_:integer):integer;
  function squareFound(col_,row_,offset:integer):boolean;
  function offsetSquareFound(col_,row_,offset,rotation:integer):boolean;
  function offsetSquareCount(col_,row_,offset:integer):integer;
  public
  constructor create(filename:string; paintbox_:TPaintbox = nil);
  procedure runPartOne; override;
  procedure runPartTwo; override;
  end;

implementation
var
  grid: T2DStringArray;
  gridBounds:TPoint;

{ TDayThree }

procedure TDayThree.populateGrid;
var
  index:integer;
begin
  for index:=0 to pred(puzzleInputLines.size) do
  grid.push(puzzleInputLines[index]);
  gridBounds:=TPoint.Create(puzzleInputLines[0].Length,puzzleInputLines.size);
end;

procedure TDayThree.runPuzzle(partOne:Boolean = true);
var
  row,col:integer;
  squares:integer;
begin
  squares:=0;
  for col:=0 to pred(grid.size(0)) do
    for row:=0 to pred(grid.rows) do
    //if grid[row][col] = '#' then
      squares:=squares + squareCount(col,row,partOne);
  results.add('squares found '+squares.toString);
end;

function TDayThree.squareCount(col_, row_: integer;partOne:boolean): integer;
var
  offset,maxGridSpace:integer;
begin
  //we know pos x_,y_ is a #
  //Now while not out of bounds
  //look at x+n,y x,y+n x+n, y+n and see if they're also #
  //Continue until we hit the edge of the grid.
  result:=0;
  maxGridSpace:=getMaxGridSpace(col_,row_);
  if (maxGridSpace = 0) then exit;
  for offset:=1 to maxGridSpace do
    begin
    if squareFound(col_,row_,offset) then result:=result + 1;
    if not partOne then result:= result + offsetSquareCount(col_,row_,offset);
    end;
end;

function TDayThree.getMaxGridSpace(col_, row_: integer): integer;
var
  maxX,maxY:integer;
begin
  maxX:=gridBounds.X - (col_ + 1);
  maxY:=gridBounds.Y - (row_ + 1);
  result:=math.Min(maxX,maxY);
end;

function TDayThree.squareFound(col_, row_, offset: integer): boolean;
begin
  result:= (grid[row_,col_] = '#')
        and(grid[row_,col_+offset] = '#')
        and(grid[row_+offset,col_] = '#')
        and(grid[row_+offset,col_+offset] = '#');
end;

function TDayThree.offsetSquareFound(col_, row_, offset, rotation:integer): boolean;
begin
  result:= (grid[row_,col_+rotation] = '#')
        and(grid[row_+rotation,col_+offset] = '#')
        and(grid[row_+offset-rotation,col_] = '#')
        and(grid[row_+offset,col_+offset-rotation] = '#');
end;

//Here we want to find arrangements where there is a square, but its corners
//are offset. This only works if the offset is > 1
function TDayThree.offsetSquareCount(col_, row_, offset: integer): integer;
var
  rotation:integer;
begin
  result:=0;
  if (offset = 0) then exit;
  for rotation:=1 to pred(offset) do
    if offsetSquareFound(col_,row_,offset,rotation) then result:=result + 1;
end;

constructor TDayThree.create(filename:string;paintbox_:TPaintbox);
begin
inherited create(filename,'Day 3',paintbox_);
grid:=T2DStringArray.create;
//parent loads the file as a string and converts to string array;
end;

procedure TDayThree.runPartOne;
begin
  results.Clear;
  populateGrid;
  runPuzzle;
end;

procedure TDayThree.runPartTwo;
begin
  results.Clear;
  populateGrid;
  runPuzzle(false);
end;


end.

                
