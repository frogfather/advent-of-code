unit day11;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,  aocPuzzle,LazLogger,ExtCtrls,Graphics,arrayUtils,math;
type

  { TDayEleven}
  TDayEleven = class(TAocPuzzle)
  private
  function getSize(opts_:TPoint64Array):int64;
  function condense(arr_:TPoint64Array):TPoint64Array;
  function zip(arr1_,arr2_:TInt64Array):TPoint64Array;
  function preImages(limit_:int64;line_:String):TInt64Array;
  function cutInterval(arr:TInt64Array;start_,end_:Int64):TPoint64Array;
  function sortAndDedup(arr:TInt64Array):TInt64Array;
  function getIdCount:int64;
  function conditionIsTrue(input_:int64;condition_:string):Boolean;
  function runInstructions(input_:int64):int64;
  function runInstruction(instruction_:string;input_:int64):int64;
  public
  constructor create(filename:string; paintbox_:TPaintbox = nil);
  procedure runPartOne; override;
  procedure runPartTwo; override;
  end;

implementation

{ TDayEleven }

function TDayEleven.getSize(opts_: TPoint64Array): int64;
var
  index:integer;
begin
  result:=0;
  for index:=0 to pred(opts_.size)do
    result:=result + opts_[index].Y - opts_[index].X + 1;
end;

function TDayEleven.condense(arr_: TPoint64Array): TPoint64Array;
var
  noStart:Boolean;
  startVal,endVal:Int64;
  index:integer;
  newPoint:TPoint64;
begin
  result:=TPoint64Array.create;
  noStart:=true;
  sort(arr_,arr_.size);
  for index:=0 to pred(arr_.size) do
    begin
    if noStart then
      begin
      startVal:=arr_[index].X;
      endVal:=arr_[index].Y;
      noStart:=false;
      end
    else if arr_[index].X > endVal + 1 then
      begin
      newPoint.X:=startVal;
      newPoint.Y:=endVal;
      result.push(newPoint);
      startVal:=arr_[index].X;
      endVal:=arr_[index].Y;
      end
    else endVal:=math.Max(endVal,arr_[index].Y);
    end;
  if not noStart then
    begin
    newPoint.X:=startVal;
    newPoint.Y:=endVal;
    result.push(newPoint);
    end;
end;

function TDayEleven.zip(arr1_, arr2_: TInt64Array): TPoint64Array;
var
  index:integer;
  newPoint64:TPoint64;
begin
  result:=TPoint64Array.create;
  for index:=0 to pred(math.Min(arr1_.size,arr2_.size)) do
    begin
    newPoint64.X:=arr1_[index];
    newPoint64.Y:=arr2_[index];
    result.push(newPoint64);
    end;
end;

function TDayEleven.preImages(limit_: int64; line_: String): TInt64Array;
var
  isAddition,hasCondition:boolean;
  instructionAndCondition,instruction,condition:TStringArray;
  numberToAdd,nx,X,threshold:int64;
  op:String;

  function passes(y: Int64):boolean;
  begin
    result:=((op = '>') and (y > threshold))or((op = '<')and(y < threshold));
  end;
begin
  result:=TInt64Array.create;
  instructionAndCondition:=line_.Split('if',TStringSplitOptions.ExcludeEmpty);
  instruction:=instructionAndCondition[0].Trim.Split(' ',TStringSplitOptions.ExcludeEmpty);
  isAddition:=(instruction[3].Trim = '+');
  hasCondition:= (instructionAndCondition.size = 2);
  if isAddition then
    begin
    numberToAdd:=instruction[4].ToInt64;
    nx:=limit_ - numberToAdd;
    end
  else
    begin
    X:=instruction[2].ToInt64;
    nx:=X - limit_;
    end;
  if hasCondition then
    begin
    condition:=instructionAndCondition[1].Trim.Split(' ',TStringSplitOptions.ExcludeEmpty);
    op:=condition[1];
    threshold:=condition[2].ToInt64;
    //Pass is condition is > and limit_ > threshold
    //or condition is < and limit_ < threshold
    if not passes(limit_) then result.push(limit_);
    if passes(nx) then result.push(nx);
    end else result.push(nx);
end;

function TDayEleven.cutInterval(arr: TInt64Array; start_, end_: Int64
  ): TPoint64Array;
var
  trimmedArr:TInt64Array;
  index:integer;
  newPoint64:TPoint64;
  newStart:Int64;
begin
  trimmedArr:=TInt64Array.create;
  for index:=0 to pred(arr.size) do
    if (arr[index] >= start_)and(arr[index] <= end_)
    then trimmedArr.push(arr[index]);
  sort(trimmedArr,trimmedArr.size);
  result:=TPoint64Array.create;
  newStart:=start_;
  for index:=0 to pred(trimmedArr.size)do
    begin
    newPoint64.X:=newStart;
    newPoint64.Y:=trimmedArr[index];
    result.push(newPoint64);
    newStart:=trimmedArr[index]+1;
    end;
  if (newStart <= end_) then
    begin
    newPoint64.X:=newStart;
    newPoint64.Y:=end_;
    result.push(newPoint64);
    end;
end;

function TDayEleven.sortAndDedup(arr: TInt64Array): TInt64Array;
var
  index:integer;
begin
  result:=TInt64Array.create;
  for index:=0 to pred(arr.size) do
    if (result.indexOf(arr[index]) = -1) then result.push(arr[index]);
  sort(result,result.size);
end;

function TDayEleven.getIdCount: int64;
const offsets:TIntArray = (-1,0,1);
var
  index,optionIndex,checkIndex,zipIndex,dt,cutIntervalIndex:integer;
  options,nOptions,toCheck,zipped,cutIntervals:TPoint64Array;
  newOption,newNOption:TPoint64;
  thresholds,pre_S,pre_E:TInt64Array;
  instructionAndCondition,instruction,condition:TStringArray;
  hasCondition,isAddition:boolean;
  threshold,amount1:int64;
begin
  options:=TPoint64Array.create;
  nOptions:=TPoint64Array.create;
  thresholds:=TInt64Array.create;
  toCheck:=TPoint64Array.create;
  pre_S:=TInt64Array.create;
  pre_E:=TInt64Array.create;
  newOption.X:=2026;
  newOption.Y:=2026;
  options.push(newOption);
  for index:= pred(puzzleInputLines.size) downto 0 do
    begin
    nOptions.clear;
    thresholds.Clear;
    instructionAndCondition:=puzzleInputLines[index].Split('if',TStringSplitOptions.ExcludeEmpty);
    instruction:=instructionAndCondition[0].Trim.Split(' ',TStringSplitOptions.ExcludeEmpty);
    isAddition:=(instruction[3].Trim = '+');
    hasCondition:= (instructionAndCondition.size = 2);
    if hasCondition then
      begin
      condition:=instructionAndCondition[1].Split(' ',TStringSplitOptions.ExcludeEmpty);
      threshold:=condition[pred(condition.size)].ToInt64;
      for dt:=0 to 2 do
        thresholds.push(threshold+offsets[dt]);
      if isAddition then
        begin
        //number is item 4
        amount1:=instruction[4].Trim.ToInt64;
        for dt:=0 to 2 do
          begin
          thresholds.push(threshold + amount1 + offsets[dt]);
          thresholds.push(threshold - amount1 + offsets[dt]);
          end;
        end else
        begin
        //number is item 2
        amount1:=instruction[2].Trim.ToInt64;
        for dt:=0 to 2 do
          begin
          thresholds.push(amount1+threshold + offsets[dt]);
          thresholds.push(amount1 - threshold + offsets[dt]);
          end;
        end;
      end;
    thresholds:=sortAndDedup(thresholds);
    toCheck.clear;
    for optionIndex:=0 to pred(options.size) do
      begin
      if (options[optionIndex].X > options[optionIndex].Y) then results.Add('Oops! Option '+optionIndex.ToString+' is wrong '+options[optionIndex].X.ToString+':'+options[optionIndex].Y.ToString);
      cutIntervals:=cutInterval(thresholds,options[optionIndex].X,options[optionIndex].Y);
      for cutIntervalIndex:=0 to pred(cutIntervals.size)do
      toCheck.push(cutIntervals[cutIntervalIndex]);
      end;
    for checkIndex:=0 to pred(toCheck.size) do
      begin
      pre_S:=preImages(toCheck[checkIndex].X,puzzleInputLines[index]);
      pre_E:=preImages(toCheck[checkIndex].Y,puzzleInputLines[index]);
      zipped:=zip(pre_S,pre_E);
      for zipIndex:=0 to pred(zipped.size) do
        begin
        newNOption.X:=math.Min(zipped[zipIndex].X,zipped[zipIndex].Y);
        newNOption.Y:=math.Max(zipped[zipIndex].X,zipped[zipIndex].Y);
        nOptions.push(newNOption);
        end;
      end;
    options:=condense(nOptions);
    end;
  result:=getSize(options);
end;

function TDayEleven.conditionIsTrue(input_: int64; condition_: string
  ): Boolean;
var
  conditionParts:TStringArray;
  isLessThan:Boolean;
  comparison:Int64;
begin
conditionParts:=condition_.Split(' ',TStringSplitOptions.ExcludeEmpty);
comparison:=conditionParts[2].Trim.ToInt64;
isLessThan:=(conditionParts[1].Trim = '<');
if isLessThan then result:= input_ < comparison
else result:=input_ > comparison;
end;

//Run each instruction in sequence
function TDayEleven.runInstructions(input_: int64): int64;
var
  index:integer;
  output:int64;
begin
  output:=input_;
  for index:=0 to pred(puzzleInputLines.size) do
    output:= runInstruction(puzzleInputLines[index],output);
  result:=output;
end;

function TDayEleven.runInstruction(instruction_: string; input_: int64): int64;
var
  instructionAndCondition,instruction:TStringArray;
  hasCondition,isAddition:boolean;
  amount1,amount2:int64;
begin
//Split on if first. It'll be blank if there's no condition
instructionAndCondition:=instruction_.Split('if',TStringSplitOptions.ExcludeEmpty);
instruction:=instructionAndCondition[0].Trim.Split(' ',TStringSplitOptions.ExcludeEmpty);
hasCondition:= (instructionAndCondition.size = 2);
if (instruction[2].Trim = 'acc') then
  begin
  amount1:=input_;
  amount2:=instruction[4].Trim.ToInt64;
  end else
  begin
  amount1:=instruction[2].Trim.ToInt64;
  amount2:=input_;
  end;
isAddition:=(instruction[3].Trim = '+');
if hasCondition and not conditionIsTrue(input_,instructionAndCondition[1]) then result:=input_
else
  begin
  if isAddition then result:=amount1 + amount2
  else result:=amount1 - amount2;
  end;
//results.Add('After operation '+result.ToString);
end;

constructor TDayEleven.create(filename:string;paintbox_:TPaintbox);
begin
inherited create(filename,'Day 11',paintbox_);
//parent loads the file as a string and converts to string array;
end;

procedure TDayEleven.runPartOne;
var
  ans:int64;
begin
  results.Clear;
  ans:=runInstructions(2026);
  results.Add('Result is '+ans.ToString);
end;

procedure TDayEleven.runPartTwo;
var
  idCount:int64;
begin
  results.Clear;
  idCount:=getIdCount;
  results.add(IdCount.ToString);
end;


end.

                
