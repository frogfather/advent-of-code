unit day7;

{$mode objfpc}{$H+}
{$MODESWITCH ADVANCEDRECORDS}
{$modeswitch TypeHelpers}

interface

uses
  Classes, SysUtils,  aocPuzzle,LazLogger,ExtCtrls,Graphics,arrayUtils,math;
type

  { TInstruction }

  TInstruction = class(TInterfacedObject)
  private
  fid:integer;
  fLabel:String;
  fOp: string;
  fRelation1Name:string;
  fRelation2Name:string;
  fRelation1Pos:TPoint;
  fRelation2Pos:TPoint;
  fPos:TPoint;
  fIgnore:Boolean;
  function isValueSet:boolean;
  public
  constructor create(id_:integer;label_,op_,relation1Name_,relation2Name_:string);
  property id:integer read fId;
  property label_:string read fLabel;
  property op: string read fOp;
  property relation1Name:string read fRelation1Name;
  property relation2Name:string read fRelation2Name;
  property relation1Pos:TPoint read fRelation1Pos write fRelation1Pos;
  property relation2Pos:TPoint read fRelation2Pos write fRelation2Pos;
  property position:TPoint read fPos write fPos;
  property valueSet:boolean read isValueSet;
  property ignore: boolean read fIgnore write fIgnore;
  end;

  TInstructions = array of TInstruction;

  { TInstructionsHelper }

  TInstructionsHelper = type helper for TInstructions
  function size: integer;
  function push(element:TInstruction):integer;
  function indexOf(element:integer):integer;
  function indexOf(name_:string):integer;
  procedure clear;
  end;

  { TDaySeven}
  TDaySeven = class(TAocPuzzle)
  private
  function addInstruction(label_,op_,relation1Name_,relation2Name_:string;relation1Pos_,relation2Pos_,position_:TPoint):TInstruction;
  procedure extractInstructions;
  public
  constructor create(filename:string; paintbox_:TPaintbox = nil);
  procedure runPartOne; override;
  procedure runPartTwo; override;
  end;

implementation

var
  Instructions:TInstructions;

{ TInstruction }

function TInstruction.isValueSet: boolean;
begin
  result:=(fPos.X <> 0)or(fPos.Y <> 0);
end;

constructor TInstruction.create(id_:integer;label_, op_, relation1Name_,
  relation2Name_: string);
begin
  fId:=id_;
  fLabel:=label_;
  fOp:=op_;
  fRelation1Name:=relation1Name_;
  fRelation2Name:=relation2Name_;
  fRelation1Pos:=TPoint.Create(0,0);
  fRelation2Pos:=TPoint.Create(0,0);
  fPos:=TPoint.Create(0,0);
  fIgnore:=false;
end;

{ TInstructionsHelper }

function TInstructionsHelper.size: integer;
begin
  result:=length(self);
end;

function TInstructionsHelper.push(element: TInstruction): integer;
begin
  insert(element,self,length(self));
result:=self.size;
end;

function TInstructionsHelper.indexOf(element: integer): integer;
var
  index:integer;
begin
result:=-1;
for  index:=0 to pred(self.size) do
  if self[index].fId = element then
  begin
  result:=index;
  exit;
  end;
end;

function TInstructionsHelper.indexOf(name_: string): integer;
var
  index:integer;
begin
result:=-1;
for  index:=0 to pred(self.size) do
  if self[index].label_ = name_ then
  begin
  result:=index;
  exit;
  end;
end;

procedure TInstructionsHelper.clear;
begin
  setLength(self,0);
end;


{ TDaySeven }

function TDaySeven.addInstruction(label_,op_,relation1Name_,relation2Name_:string;
  relation1Pos_,relation2Pos_,position_:TPoint):TInstruction;
var
  newInstruction:TInstruction;
begin
  newInstruction:=TInstruction.create(instructions.size+1,label_,op_,relation1Name_,relation2Name_);
  newInstruction.position:=position_;
  newInstruction.relation1Pos:=relation1Pos_;
  newInstruction.relation2Pos:=relation2Pos_;
  instructions.push(newInstruction);
  result:=newInstruction;
end;

//Types of instruction:
//WWC between WBCCMH and GMVFJ
//BF is +145,-107 from HVB
//SSVS at 18663,11471
procedure TDaySeven.extractInstructions;
var
  instructionSet:TstringArray;
  index,itemsUpdated,instruction1Index,instruction2Index,newX,newY:integer;
  currentInstruction:string;
  instruction1,instruction2:TInstruction;
  instructionLabel,opName:String;
  r1Name,r2Name:string;
  r1Pos,r2Pos,actualPosition:TPoint;
begin
  results.Add('Instructions in input '+PuzzleInputLines.size.toString);
  puzzleInputLines.size;
  for index:=0 to pred(puzzleInputLines.size) do
  begin
  currentInstruction:=puzzleInputLines[index]
  .replace('is between','between')
  .replace('is at','at');
  instructionSet:=currentInstruction.Split(' ');
  instructionLabel:=instructionSet[0];
  if (instructionSet[1]='between') then
    begin
    opName:='BETWEEN';
    r1Name:=instructionSet[2];
    r2Name:=instructionSet[4];
    r1Pos:=TPoint.Create(0,0);
    r2Pos:=TPoint.Create(0,0);
    actualPosition:=TPoint.Create(0,0);
    end else
  if (instructionSet[1]='at') then
    begin
    opName:='ABS';
    r1Name:='';
    r2Name:='';
    r1Pos:=TPoint.Create(0,0);
    r2Pos:=TPoint.Create(0,0);
    actualPosition:=TPoint.Create(InstructionSet[2].Split(',')[0].ToInteger,InstructionSet[2].Split(',')[1].ToInteger);
    end else
  if (instructionSet[1]='is')and(instructionSet[3]='from')then
    begin
    opName:='OFFSET';
    r1Name:=instructionSet[4];
    r2Name:='-';
    r1Pos:=TPoint.Create(InstructionSet[2].Split(',')[0].Replace('+','').ToInteger,InstructionSet[2].Split(',')[1].ToInteger);
    r2Pos:=TPoint.Create(0,0);
    actualPosition:=TPoint.Create(0,0);
    end;
  addInstruction(instructionLabel,opName,r1Name,r2Name,r1Pos,r2Pos,actualPosition);
  end;
  //Find entries that don't have valueSet that reference other items that do
  //We can ignore ABS entries because they're already set
  repeat
  itemsUpdated:=0;
  for index:=0 to pred(instructions.size) do
    if (instructions[index].op <> 'ABS')
       and(instructions[index].ignore = false)
       and not instructions[index].isValueSet then
      begin
      //If it's OFFSET see if the single thing it's offset from has an actual value
      //If it's BETWEEN see if both the things it's between have actual values
      if (instructions[index].op = 'OFFSET') then
        begin
        instruction1Index:=instructions.indexOf(instructions[index].relation1Name);
        if (instruction1Index = -1) then
          begin
          instructions[index].ignore:=true;
          //results.Add('Ignore item '+instructions[index].label_);
          end else
          begin
          instruction1:=instructions[instruction1Index];
          if(instruction1.isValueSet) then
            begin
            //Calculate the offset and set it on this item
            //r1Pos on this item is the offset
            //position on the related item is its actual position
            results.Add('Position of '+instructions[index].label_+' before modification '+instructions[index].position.X.ToString+':'+instructions[index].position.Y.ToString);
            results.add('Position of relative item '+instruction1.position.X.ToString+':'+instruction1.position.Y.ToString);
            results.add('Offset from relative item '+instructions[index].relation1Pos.X.ToString+':'+instructions[index].relation1Pos.Y.ToString);
            newX:=instruction1.position.X + instructions[index].relation1Pos.X;
            newY:=instruction1.position.Y + instructions[index].relation1Pos.Y;
            actualPosition:=TPoint.Create(instruction1.position.X + instructions[index].relation1Pos.X,instruction1.position.Y + instructions[index].relation1Pos.Y);
            instructions[index].position:=actualPosition;
            results.add('Update '+instructions[index].label_+' with '+instructions[index].position.X.ToString+':'+instructions[index].position.Y.ToString);
            itemsUpdated:=itemsUpdated + 1;
            end;
          end;
        end else
      if (instructions[index].op = 'BETWEEN') then
        begin
        instruction1Index:=instructions.indexOf(instructions[index].relation1Name);
        instruction2Index:=instructions.indexOf(instructions[index].relation2Name);
        if (instruction1Index = -1) or (instruction2Index = -1)then
          begin
          instructions[index].ignore:=true;
          //results.Add('Ignore item '+instructions[index].label_);
          end else
          begin
          instruction1:=instructions[instruction1Index];
          instruction2:=instructions[instruction2Index];
          if(instruction1.isValueSet and instruction2.isValueSet) then
            begin
            //Calculate the midpoint and set it on this item
            //midpoint is abs(x1-x2) etc
            results.Add('Position of '+instructions[index].label_+' before modification '+instructions[index].position.X.ToString+':'+instructions[index].position.Y.ToString);
            results.add('Position of relative item 1 '+instruction1.position.X.ToString+':'+instruction1.position.Y.ToString);
            results.add('Position of relative item 2 '+instruction2.position.X.ToString+':'+instruction2.position.Y.ToString);
            //midpoint between (x1,y1) and (x2,y2) is
            newX:=math.Min(instruction1.position.X,instruction2.position.X) + ((math.Max(instruction1.position.X,instruction2.position.X) - math.Min(instruction1.position.X,instruction2.position.X)) div 2);
            newY:=math.Min(instruction1.position.Y,instruction2.position.Y) + ((math.Max(instruction1.position.Y,instruction2.position.Y) - math.Min(instruction1.position.Y,instruction2.position.Y)) div 2);
            actualPosition:=TPoint.Create(newX,newY);
            instructions[index].position:=actualPosition;
            results.Add('New position of '+instructions[index].label_+' '+instructions[index].position.X.ToString+':'+instructions[index].position.Y.ToString);
            itemsUpdated:=itemsUpdated + 1;
            end;
          end;
        end;
      end;
  results.Add('Items updated '+itemsUpdated.ToString);
  until itemsUpdated=0;
end;

constructor TDaySeven.create(filename:string;paintbox_:TPaintbox);
begin
inherited create(filename,'Day 7',paintbox_);
instructions:=TInstructions.create;
//parent loads the file as a string and converts to string array;
end;

procedure TDaySeven.runPartOne;
begin
  results.Clear;
  instructions.clear;
  extractInstructions;
end;

procedure TDaySeven.runPartTwo;
begin
  results.Clear;
  instructions.clear;
end;


end.

                
