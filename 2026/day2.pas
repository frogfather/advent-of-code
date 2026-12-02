unit day2;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,  aocPuzzle,LazLogger,ExtCtrls,Graphics,arrayUtils;
type

  { TDayTwo}
  TDayTwo = class(TAocPuzzle)
  private
  function instructionForGreatestDistance(start_,availableInstructions:string):string;
  function wayPointToValue(waypoint_:string):integer;
  function calculateDistance(start_,end_:integer):integer;
  function occurrences(waypoint_:string;input_:String):integer;
  function removeFirstInstance(wayPoint_,instructions_:string):String;
  public
  constructor create(filename:string; paintbox_:TPaintbox = nil);
  procedure runPartOne; override;
  procedure runPartTwo; override;
  end;

implementation

var wayPoints: TStringArray = ('r','o','y','g','b','v');

{ TDayTwo }

function TDayTwo.instructionForGreatestDistance(start_,
  availableInstructions: string): string;
var
  index,maxIndex,maxDistance,instructionDistance:integer;
begin
  //Calculate distance for each entry in availableInstructions and return largest
  result:='';
  if (availableInstructions.Length = 0) then exit;
  maxDistance:=0;
  for index:=0 to pred(availableInstructions.Length) do
    begin
    instructionDistance:=calculateDistance(wayPointToValue(start_),wayPointToValue(availableInstructions.Substring(index,1)));
    if InstructionDistance > maxDistance then
      begin
      maxDistance:=instructionDistance;
      maxIndex:=index;
      end;
    end;
  result:=availableInstructions.Substring(maxIndex,1);
end;

function TDayTwo.wayPointToValue(waypoint_: string): integer;
begin
  result:=wayPoints.indexOf(waypoint_);
end;

function TDayTwo.calculateDistance(start_, end_: integer): integer;
begin
  result:=end_ - start_;
  if result < 1 then result:=result + 6;
end;

function TDayTwo.occurrences(waypoint_: string; input_: String): integer;
var
  index:integer;
begin
  //return the number of times the input occurs in the input
  result:=0;
  for index:=0 to pred(input_.Length) do
    if (input_.Substring(index,1) = waypoint_) then result:=result + 1;
end;

function TDayTwo.removeFirstInstance(wayPoint_, instructions_: string): String;
var
  index:integer;
begin
  index:=instructions_.IndexOf(wayPoint_);
  result:=instructions_.Remove(index,1);
end;

constructor TDayTwo.create(filename:string;paintbox_:TPaintbox);
begin
inherited create(filename,'Day 2',paintbox_);
//parent loads the file as a string and converts to string array;
end;

procedure TDayTwo.runPartOne;
var
  instructionList,currentWayPoint,currentInstruction:String;
  index,distance,calculatedDistance:integer;
begin
  results.Clear;
  instructionList:=puzzleInput.Trim;
  currentWayPoint:='r';
  distance:=0;
  for index:=0 to pred(length(instructionList)) do
    begin
    currentInstruction:=puzzleInput.Substring(index,1);
    calculatedDistance:=calculateDistance(wayPointToValue(currentWayPoint),wayPointToValue(currentInstruction));
    distance:=distance + calculatedDistance;
    currentWayPoint:=currentInstruction;
    end;
  results.Add('distance is '+distance.ToString);
end;

procedure TDayTwo.runPartTwo;
var
  instructionList,currentWayPoint,selectedInstruction:string;
  distanceForSelectedInstruction:integer;
  overallDistance:integer;
begin
  results.Clear;
  instructionList:=puzzleInput.Trim;
  currentWayPoint:='r';
  overallDistance:=0;
  //given the current way point, find the instruction in the input that will cause it to move furthest
  while (instructionList.Length > 0) do
  begin
  selectedInstruction:=instructionForGreatestDistance(currentWayPoint,instructionList);
  if (selectedInstruction <> '') then
    begin
    distanceForSelectedInstruction:=calculateDistance(wayPointToValue(currentWayPoint),wayPointToValue(selectedInstruction));
    overallDistance:=overallDistance + distanceForSelectedInstruction;
    results.Add('Waypoint '+currentWayPoint+' Selected: '+selectedInstruction+' with distance '+distanceForSelectedInstruction.ToString);
    instructionList:=removeFirstInstance(selectedInstruction,instructionList);
    results.Add('Instruction list is now '+instructionList.Length.ToString);
    currentWayPoint:=selectedInstruction;
    end;
  end;
  results.Add('Total distance is '+overallDistance.ToString);
end;


end.

                
