unit day1;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,  aocPuzzle,LazLogger,ExtCtrls,Graphics,arrayUtils;
type

  { TDayOne}
  TDayOne = class(TAocPuzzle)
  private
  procedure populateMap;
  procedure populateFrequencyMap;
  procedure updateMap(entry_:string);
  public
  constructor create(filename:string; paintbox_:TPaintbox = nil);
  procedure runPartOne; override;
  procedure runPartTwo; override;
  end;

implementation

var
  map,mapSortedByFrequency: TStringIntMap;

{ TDayOne }

procedure TDayOne.populateMap;
var
  index:integer;
begin
  map.Clear;
  map.Sorted:=true;
  //Add the entries and their frequencies
  for index:=0 to pred(puzzleInputLines.size) do
    updateMap(puzzleInputLines[index]);
end;

procedure TDayOne.populateFrequencyMap;
var
  index,maxCount,count:integer;
begin
  //Now find the highest number of repeats
  maxCount:=0;
  for index:=0 to pred(map.Count) do
    if map.Data[index] > maxCount then maxCount:=map.Data[index];

  //Now create a second map and add the entries in order of frequency descending
  mapSortedByFrequency.Clear;
  for count:= maxCount downTo 1 do
    for index:=0 to pred(map.Count) do
    begin
    if map.Data[index] = count then
      mapSortedByFrequency.AddOrSetData(map.Keys[index],map.Data[index]);
    end;
end;

procedure TDayOne.updateMap(entry_: string);
var
  currentValue,mapIndex:integer;
begin
  if map.Find(entry_,mapIndex) then
    begin
    currentValue:=map.Data[mapIndex];
    map.Data[mapIndex]:=currentValue + 1;
    end else
    begin
    map.AddOrSetData(entry_,1);
    end;
end;

constructor TDayOne.create(filename:string;paintbox_:TPaintbox);
begin
inherited create(filename,'Day 1',paintbox_);
map:=TStringIntMap.Create;
mapSortedByFrequency:=TStringIntMap.Create;
//parent loads the file as a string and converts to string array;
end;

procedure TDayOne.runPartOne;
var
  index,product:integer;
begin
  results.Clear;
  populateMap;
  populateFrequencyMap;
  //Add first three entries
  product:=1;
  for index:= 0 to 2 do
    begin
    results.add('Entry '+(index+1).ToString+': '+mapSortedByFrequency.Keys[index]+' with frequency '+mapSortedByFrequency.Data[index].ToString);
    product:=product * mapSortedByFrequency.Keys[index].ToInteger;
    end;
  results.add('product is '+product.ToString);
end;

procedure TDayOne.runPartTwo;
 var
   index,product:integer;
begin
  results.Clear;
  populateMap;
  populateFrequencyMap;
  //Add last three entries
  product:=1;
  for index:= pred(mapSortedByFrequency.Count) downto pred(mapSortedByFrequency.Count)-2 do
    begin
    results.add('Entry '+(index+1).ToString+': '+mapSortedByFrequency.Keys[index]+' with frequency '+mapSortedByFrequency.Data[index].ToString);
    product:=product * mapSortedByFrequency.Keys[index].ToInteger;
    end;
  results.add('product is '+product.ToString);
end;


end.

                
