unit day5;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,  aocPuzzle,LazLogger,ExtCtrls,Graphics,arrayUtils,aocUtils,RegExpr;
type

  { TDayFive}
  TDayFive = class(TAocPuzzle)
  private
  function runPuzzle:integer;
  function convert(input_:integer;operation:string):integer;
  function matches(input_,pattern_:string):boolean;
  function substitute(input_:integer;op:string):integer;
  procedure doButtonPresses(currentValue_:integer;operations:TStringArray;recursionDepth_:integer = 0);
  public
  constructor create(filename:string; paintbox_:TPaintbox = nil);
  procedure runPartOne; override;
  procedure runPartTwo; override;
  end;

implementation

{ TDayFive }
var
  alreadySeen:TIntArray;

function TDayFive.runPuzzle: integer;
var
  generatedNumbers:TIntArray;
  allInputs:TStringArray;
  firstIndex,secondIndex,thirdIndex,index:integer;
  initialNumber,generatedNumber:integer;
begin
  result:=0;
  generatedNumbers:=TIntArray.create;
  allInputs:=PuzzleInputLines[0].Split(' ');
  //If initial item is not a number, then set initial number to 0
  initialNumber:=0;
  for firstIndex:=0 to pred(allInputs.size) do
    for secondIndex:=0 to pred(allInputs.size) do
      for thirdIndex:=0 to pred(allInputs.size) do
        begin
        results.Add('Initial '+initialNumber.ToString + ' op 1 '+AllInputs[secondIndex]+' op 2 '+AllInputs[thirdIndex]);
        generatedNumber:=convert(convert(convert(initialNumber,allInputs[firstIndex]),allInputs[secondIndex]),allInputs[thirdIndex]);
        results.Add('Generated number '+generatedNumber.toString);
        if (generatedNumbers.indexOf(generatedNumber) = -1) then
          generatedNumbers.push(generatedNumber);
        end;
  for index:=0 to pred(generatedNumbers.size) do
    result:=result+generatedNumbers[index];
end;

//PuzzleInput is a single line of items with spaces
//Entries may be [*n],[/n],[oct],[n->m],[bksp]
function TDayFive.convert(input_: integer;operation:string): integer;
var
  op:string;
begin
  op:=operation.Replace('[','').Replace(']','');
  if op.Length = 1
     then result:=(input_.ToString+op).ToInteger
  else if matches(op,'\*\d')
     then result:=input_ * op.Substring(1).ToInteger
  else if matches(op,'\/\d')
    then result:= input_ div op.Substring(1).ToInteger
  else if matches(op,'^oct')
    then result:=decimalToOctal(input_)
  else if matches(op,'^bksp')
    then result:=input_ div 10
  else if matches(op,'^\d->\d')
    then result:=substitute(input_,op);
end;

function TDayFive.matches(input_,pattern_: string): boolean;
var
  regex: TRegExpr;
begin
  regex := TRegExpr.Create;
  regex.Expression := pattern_;
  result:=regex.Exec(input_)
end;

//op is in form n->m
function TDayFive.substitute(input_: integer; op: string): integer;
var
  values:TStringArray;
begin
  values:=op.Replace('->',',').Split(',');
  result:=input_.ToString.Replace(values[0],values[1]).ToInteger;
end;

procedure TDayFive.doButtonPresses(currentValue_:integer;operations:TStringArray;recursionDepth_:integer = 0);
var
  index,valueAfterOp:integer;
begin
  for index:=0 to pred(operations.size)do
    begin
    valueAfterOp:=convert(currentValue_,operations[index]);
    if (valueAfterOp <= 9999) and (alreadySeen.indexOf(valueAfterOp) = -1)
    then
      begin
      alreadySeen.push(valueAfterOp);
      doButtonPresses(valueAfterOp,operations,recursionDepth_+1);
      end;
    end;
end;


constructor TDayFive.create(filename:string;paintbox_:TPaintbox);
begin
inherited create(filename,'Day 5',paintbox_);
alreadySeen:=TIntArray.create;
//parent loads the file as a string and converts to string array;
end;

procedure TDayFive.runPartOne;
var
  sum:integer;
begin
  results.Clear;
  sum:=runPuzzle;
  results.add('Sum is '+sum.toString);
end;

procedure TDayFive.runPartTwo;
var
  allInputs:TStringArray;
  index:integer;
  totalCount:Int64;
begin
  results.Clear;
  totalCount:=0;
  alreadySeen.clear;
  allInputs:=PuzzleInputLines[0].Split(' ');
  doButtonPresses(0,allInputs);
  results.add('Already seen count '+alreadySeen.size.toString);
  for index:=0 to pred(alreadySeen.size)do
    totalCount:=totalCount + alreadySeen[index];
  results.add('Total count '+totalCount.toString);
end;


end.

                
