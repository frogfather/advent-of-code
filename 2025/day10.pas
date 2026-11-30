unit day10;

{$mode objfpc}{$H+}
{$MODESWITCH ADVANCEDRECORDS}
{$modeswitch TypeHelpers}

interface

uses
  Classes, SysUtils,  aocPuzzle,LazLogger,ExtCtrls,Graphics,arrayUtils;
type
  { TPushButton }
  TPushButton = class(TInterfacedObject)
  private
  fAffected: TBits;
  public
  constructor create(sequence:String;_length:integer);
  end;

  { TPushButtons }
  TPushButtons = array of TPushButton;

  { TPushButtonHelper }
  TPushButtonHelper = type helper for TPushButtons
  function size: integer;
  function push(element:TPushButton):integer;
  procedure clear;
  end;

  { TMachine }
  TMachine = class(TInterfacedObject)
  private
  fLights: TBits;
  fExpected: TBits;
  fButtons: TPushButtons;
  fJoltages: TIntArray;
  fFewestPresses: Integer;
  function mergeButtons(_buttons: TPushButtons):TBits;
  function updateSequence(sequence:TBits):TBits;
  function sequenceOverflow(sequence: TBits):Boolean;
  function sequenceMatches(actual,expected:TBits):boolean;
  procedure printSequence(seq:TBits);
  public
  procedure getFewestPresses;
  property lights:TBits read fLights;
  property expected:TBits read fExpected;
  property fewestPresses: integer read fFewestPresses;
  constructor create(_lights,_buttons,_joltages:string);
  end;

  { TMachines }
  TMachines = array of TMachine;

  { TMachinesHelper }
  TMachinesHelper = type helper for TMachines
  function size: integer;
  function push(element:TMachine):integer;
  end;

  { TDayTen}
  TDayTen = class(TAocPuzzle)
  private
  procedure loadMachines;
  procedure printMachine(id:integer);
  public
  constructor create(filename:string; paintbox_:TPaintbox = nil);
  procedure runPartOne; override;
  procedure runPartTwo; override;
  end;

implementation

var machines: TMachines;

{ TPushButton }

constructor TPushButton.create(sequence: String;_length:integer);
var
  parts: TStringArray;
  index:integer;
begin
  fAffected:=TBits.create(_length);
  parts:=sequence.Split(',');
  for index:=0 to pred(parts.size) do
    fAffected[parts[index].toInteger]:=true;
end;

{ TPushButtonHelper }

function TPushButtonHelper.size: integer;
begin
  result:=length(self);
end;

function TPushButtonHelper.push(element: TPushButton): integer;
begin
  insert(element,self,length(self));
  result:=self.size;
end;

procedure TPushButtonHelper.clear;
begin
  setLength(self,0);
end;

function TMachine.mergeButtons(_buttons: TPushButtons): TBits;
var
  buttonId,elementId:integer;
begin
  //Take the affected list from each button and nAnd them
  if (_buttons.size = 0) then exit;

  //Create Tbits the length of the buttons' affected property
  //and set them all to false
  result:=TBits.Create(_buttons[0].fAffected.Size);
  for elementId:=0 to pred(result.Size) do
    result[elementId]:=false;

  for buttonId:= 0 to pred(_buttons.size) do
    for elementId:=0 to pred(result.size) do
      result[elementId]:=result[elementId] xor _buttons[buttonId].fAffected[elementId];

end;

function TMachine.updateSequence(sequence: TBits): TBits;
var
  index:integer;
  carry:boolean;
begin
  result:=TBits.create(sequence.Size);
  for index:=0 to pred(result.Size)do
    result[index]:=sequence[index];
  carry:=true;
  for index:=pred(sequence.Size) downto 0 do
    begin
    if carry then
      begin
      result[index]:=sequence[index] xor carry;
      carry:=sequence[index];
      end;
    end;
end;

function TMachine.sequenceOverflow(sequence: TBits): Boolean;
var
  index:integer;
begin
  result:=false;
  for index:=0 to pred(sequence.Size) do
    if sequence[index] then exit;
  result:=true;
end;

function TMachine.sequenceMatches(actual, expected: TBits): boolean;
var
  index:integer;
begin
  result:=false;
  for index:=0 to pred(expected.Size) do
    if (actual[index] xor expected[index]) then exit;
  result:=true;
end;

procedure TMachine.printSequence(seq: TBits);
var
  index:integer;
  sOut:String;
begin
  sOut:='';
  for index:=0 to pred(seq.Size) do
    if seq[index] then sOut:=sOut+'1' else sOut:=sOut + '0';
  writeln(sOut);
end;

procedure TMachine.getFewestPresses;
var
  permutations,lightsOnWithSequence:TBits;
  index:integer;
  buttonsToUse:TPushButtons;
  sCheckSeq:String;
begin
  buttonsToUse:=TPushButtons.create;
  permutations:=TBits.Create(fButtons.Size);
  for index:=1 to pred(permutations.Size) do
    permutations[index]:=false;
  permutations[pred(permutations.size)]:=true;
  fFewestPresses:=0;
  while not sequenceOverflow(permutations) do
    begin
    buttonsToUse.clear;
    sCheckSeq:='';
    for index:=0 to pred(permutations.Size) do
      if permutations[index] then
      begin
      buttonsToUse.push(fButtons[index]);
      sCheckSeq:=sCheckSeq+index.ToString+',';
      end;
    //Now merge these buttons
    lightsOnWithSequence:=mergeButtons(buttonsToUse);
    if sequenceMatches(lightsOnWithSequence,expected)
    and ((buttonsToUse.size < fFewestPresses) or (fFewestPresses = 0))
      then fFewestPresses:=buttonsToUse.size;
    permutations:= updateSequence(permutations);
    end;
end;

{ TMachine }
constructor TMachine.create(_lights, _buttons, _joltages: string);
var
  index:integer;
  sAbuttonData:TStringArray;
  sAjoltages:TStringArray;
  expectedSequence,sButtonData:String;
begin
  expectedSequence:=_lights.Replace('[','').Replace(']','');
  fLights:=TBits.create(length(expectedSequence));
  fButtons:= TPushButtons.create;
  fExpected:=TBits.Create(length(expectedSequence));
  fJoltages:= TIntArray.create;

  for index:=0 to pred(expectedSequence.Length) do
    begin
    fLights[index]:=false;
    fExpected[index]:=expectedSequence[index+1]='#';
    end;

  sAbuttonData:=_buttons.Split(' ');
  for index:=0 to pred(sAbuttonData.size) do
    if sAButtonData[index].Replace('(','').Replace(')','') <> '' then
    begin
    sButtonData:=sAbuttonData[index].Replace('(','').Replace(')','');
    fButtons.push(TPushButton.create(sButtonData,expectedSequence.length));
    end;

  sAJoltages:=_joltages.Replace('{','').Replace('}','').Split(',');
  for index:=0 to pred(sAJoltages.size) do
    fJoltages.push(sAJoltages[index].ToInteger);
end;

{ TMachinesHelper }

function TMachinesHelper.size: integer;
begin
  result:=length(self);
end;

function TMachinesHelper.push(element: TMachine): integer;
begin
  insert(element,self,length(self));
  result:=self.size;
end;

{ TDayTen }

procedure TDayTen.loadMachines;
var
  parts:TStringArray;
  index:integer;
begin
  for index:= 0 to pred(puzzleInputLines.size) do
    begin
    parts:= puzzleInputLines[index].Split([']','{']);
    machines.push(TMachine.create(parts[0],parts[1],parts[2]));
    end;
end;

procedure TDayTen.printMachine(id: integer);
var
  index,btnIndex:integer;
  sOut,sExp,sButton:string;
  bButton:TBits;
begin
  //print the lights
  sOut:='';
  sExp:='';
  for index:=0 to pred(machines[id].fLights.size)do
    begin
    if machines[id].fLights[index] then sOut:=sOut + '#' else sOut:=sOut + '.';
    if machines[id].fExpected[index] then sExp:=sExp + '#' else sExp:=sExp + '.';
    end;
  results.add('Current output');
  results.Add(sOut);
  results.add('expected output');
  results.add(sExp);
  results.add('Buttons');
  for btnIndex:=0 to pred(machines[id].fButtons.size) do
    begin
    bButton:= machines[id].fButtons[btnIndex].fAffected;
    sButton:='';
    for index:=0 to pred(bButton.Size) do
      if bButton[index] then sButton:=sButton+'#' else sButton:=sButton+'.';
    results.add(sButton);
    end;
end;

constructor TDayTen.create(filename:string;paintbox_:TPaintbox);
begin
inherited create(filename,'Day 10',paintbox_);
machines:=TMachines.create;
//parent loads the file as a string and converts to string array;
end;

procedure TDayTen.runPartOne;
var
  index:integer;
  totalPresses:integer;
begin
  results.Clear;
  totalPresses:=0;
  setLength(machines,0);
  loadMachines;
  for index:=0 to pred(machines.size) do
    begin
    machines[index].getFewestPresses;
    totalPresses:=totalPresses + machines[index].fewestPresses;
    results.add('fewest presses for machine '+index.toString+' is '+machines[index].fewestPresses.ToString);
    end;
  results.add('sum of all presses is '+totalPresses.tostring);
end;

procedure TDayTen.runPartTwo;
var
  testFloat:double;
begin
  results.Clear;
  testFloat:=8000.3;
  results.add('The number is '+testFloat.toString);

end;


end.

                
