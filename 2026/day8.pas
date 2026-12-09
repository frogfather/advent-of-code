unit day8;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,  aocPuzzle,LazLogger,ExtCtrls,Graphics,arrayUtils,math;
type

  { TDayEight}
  TDayEight = class(TAocPuzzle)
  private
  function getPassword(seed:string;passwdStart_,passwdLength_,passwdOffset_:Int64):string;
  function getNthCharacter(n_,passwdLength_:int64;seed:string):string;
  public
  constructor create(filename:string; paintbox_:TPaintbox = nil);
  procedure runPartOne; override;
  procedure runPartTwo; override;
  end;

implementation

{ TDayEight }

function TDayEight.getPassword(seed:string;passwdStart_, passwdLength_,passwdOffset_: Int64): string;
var
  index:integer;
begin
  result:='';
  for index := 0 to pred(passwdLength_) do
      result:=result+getNthCharacter(passwdStart_-1+passwdOffset_+index,passwdLength_,seed);
end;

function TDayEight.getNthCharacter(n_,passwdLength_:int64;seed:string): string;
var
  L,s,idx,newIdx:int64;
  exp1,exp2:int64;
begin
  L:=seed.Length;
  if (n_ < L) then
     begin
     result:=seed.Substring(n_,1);
     exit;
     end;
   s:=round(int(sqrt(n_ - L)));
   while not ((n_ >= (L + (s-1)*s div 2)) and (n_ < (L + s*(s+1) div 2))) do
         s:=s+1;
   idx:= n_ - L - (s-1)*s div 2;
   newIdx:= s+s-2-idx;
   result:=getNthCharacter(newIdx,passwdLength_,seed);
end;

constructor TDayEight.create(filename:string;paintbox_:TPaintbox);
begin
inherited create(filename,'Day 8',paintbox_);
//parent loads the file as a string and converts to string array;
end;

procedure TDayEight.runPartOne;
var
  password,seed:string;
  passwdStart,passwdLength:integer;
begin
  results.Clear;
  passwdStart:=puzzleInputLines[1].Split(' ')[2].ToInteger;
  passwdLength:=puzzleInputLines[2].Split(' ')[2].ToInteger;
  seed:=puzzleInputLines[0].Split(' ')[1];
  password:=getPassword(seed,passwdStart,passwdLength,0);
  results.Add('Password is '+password);
end;

procedure TDayEight.runPartTwo;
var
  password,seed:string;
  passwdStart,passwdLength:integer;
  passwdOffset:Int64;
begin
  results.Clear;
  passwdStart:=puzzleInputLines[1].Split(' ')[2].ToInteger;
  passwdLength:=puzzleInputLines[2].Split(' ')[2].ToInteger;
  passwdOffset:=100000000000000;
  seed:=puzzleInputLines[0].Split(' ')[1];
  password:=getPassword(seed,passwdStart,passwdLength,passwdOffset);
  results.Add('Password is '+password);
end;


end.

                
