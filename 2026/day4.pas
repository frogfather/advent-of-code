unit day4;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,  aocPuzzle,LazLogger,ExtCtrls,Graphics,arrayUtils;
type

  { TDayFour}
  TDayFour = class(TAocPuzzle)
  private
  function instructionLength(input_:string):integer;
  function sequenceValid(input_,sequence_:string):boolean;
  public
  constructor create(filename:string; paintbox_:TPaintbox = nil);
  procedure runPartOne; override;
  procedure runPartTwo; override;
  end;

implementation

{ TDayFour }


//- Set sequence to first character
//- Get position in sequence by position in input mod sequence length
//- Correct position in sequence if it’s > sequence length
//- Compare expected and actual
//- If expected is not wild and actual is wild, continue
//- If expected is wild and actual is not wild, replace in sequence
//- If expected is not actual, replace entire sequence with input up to that point.
function TDayFour.instructionLength(input_: string): integer;
var
  sequence:string;
begin
  //Set sequence to first character
  sequence:=input_.Substring(0,1);
  //results.Add('Sequence start '+sequence);
  while not sequenceValid(input_,sequence) do
    begin
    if (sequence.Length < input_.Length) then
     begin
      sequence:=input_.Substring(0,sequence.Length + 1);
      //results.add('Sequence now '+sequence);
     end;
    end;
  result:=sequence.Length;
end;

function TDayFour.sequenceValid(input_, sequence_: string): boolean;
var
  expected,actual:string;
  index,seqPos:integer;
begin
  result:=true;
  for index:=0 to pred(input_.Length) do
    begin
    seqPos:=index mod sequence_.Length;
    if (seqPos >= sequence_.Length) then seqPos:=0; //Is this true?
    expected:=sequence_.Substring(seqPos,1);
    actual:=input_.Substring(index,1);
    //results.add('Index '+index.toString+' seqPos '+seqPos.toString+' expected '+expected+' actual '+ actual);
    if actual = '?' then continue
    else
      if (actual <> '?') and (expected = '?') then
      begin
      sequence_[seqPos + 1]:= actual[1];
      //results.add('Sequence now '+sequence_);
      end
    else
      if (actual <> '?') and (expected <> '?') and (actual <> expected) then
      begin
      result:=false;
      exit;
      end;
  end;
end;

constructor TDayFour.create(filename:string;paintbox_:TPaintbox);
begin
inherited create(filename,'Day 4',paintbox_);
//parent loads the file as a string and converts to string array;
end;

procedure TDayFour.runPartOne;
var
  index,totalInstructionLength:integer;
begin
  results.Clear;
  totalInstructionlength:=0;
  for index:=0 to pred(puzzleInputLines.size) do
    totalInstructionlength:=totalInstructionLength + instructionlength(puzzleInputLines[index]);
  results.add('Total '+totalInstructionLength.ToString);
end;

procedure TDayFour.runPartTwo;
var
  inputNoWrap:string;
  index,totalInstructionLength:integer;
begin
  results.Clear;
  inputNoWrap:='';
  for index:=0 to pred(puzzleInputLines.size) do
    inputNoWrap:=inputNoWrap+puzzleInputLines[index];
  totalInstructionLength:=instructionLength(inputNoWrap);
  results.add('Total '+totalInstructionLength.ToString);
end;


end.

                
