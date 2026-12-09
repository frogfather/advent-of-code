unit day8;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,  aocPuzzle,LazLogger,ExtCtrls,Graphics,arrayUtils,math;
type

  { TDayEight}
  TDayEight = class(TAocPuzzle)
  private
  function generatePassword(start_,length_:integer):string;
  function reverseString(str_:string):string;
  function getPassword(seed:string;passwdStart_,passwdLength_,passwdOffset_:Int64):string;
  function getNthCharacter(n_,passwdLength_:int64;seed:string):string;
  public
  constructor create(filename:string; paintbox_:TPaintbox = nil);
  procedure runPartOne; override;
  procedure runPartTwo; override;
  end;

implementation

{ TDayEight }

//Offset = 0
//l = 1
//copy char from offset length l
//add to end in reverse order
//move by offset (1)
//l = 2
//copy chars from 1 for 2
//rinse and repeat
function TDayEight.generatePassword(start_, length_: integer): string;
var
  offset,seqLength:integer;
  seed,sel:string;
begin
  offset:=0;
  seqLength:=1;
  seed:=puzzleInputLines[0].Split(' ')[1];
  while seed.Length < start_+length_ do
    begin
    sel:=seed.Substring(offset,seqLength);
    seed:=seed+reverseString(sel);
    offset:=offset+1;
    seqLength:=seqLength+1;
    end;
  result:=seed.Substring(start_-1,length_);
end;

function TDayEight.reverseString(str_: string): string;
var
  index:integer;
begin
  result:='';
  for index:= pred(str_.Length) downto 0 do
  result:=result + str_.Substring(index,1);
end;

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
     writeln(n_.toString +' character '+ seed.Substring(n_,1));
     //results.add(n_.toString +' character '+ seed.Substring(n_,1));
     result:=seed.Substring(n_,1);
     exit;
     end;
   s:=round(int(sqrt(n_ - L)));
   results.add('sqrt (s) '+ s.ToString);
   exp1:=(L + (s-1)*s div 2);
   exp2:=(L + s*(s+1) div 2);
   writeln('exp 1 '+exp1.ToString+' exp2 '+exp2.ToString);
   if ((n_ > (L + (s-1)*s div 2)) and (n_ < (L + s*(s+1) div 2))) = false
   then writeln('expression is false') else writeln('expression is true');
   //results.add('exp 1 '+exp1.ToString+' exp2 '+exp2.ToString);
   //while not (L+(s-1)*s//2 <= n < L+s*(s+1)//2):
   while not ((n_ > (L + (s-1)*s div 2)) and (n_ < (L + s*(s+1) div 2))) do
     begin
     s:=s+1;
     writeln('inc s '+s.ToString);
     end;
   idx:= n_ - L - (s-1)*s div 2;
   newIdx:= s+s-2-idx;
   //results.add('n= '+n_.ToString+' L= '+L.ToString+' s= '+s.ToString+' idx= '+idx.ToString+' new_idx= '+newIdx.ToString);
   writeln('n= '+n_.ToString+' L= '+L.ToString+' s= '+s.ToString+' idx= '+idx.ToString+' new_idx= '+newIdx.ToString);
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
  results.Add('Password start '+passwdStart.ToString+' password length '+PasswdLength.ToString);
  password:=getPassword(seed,passwdStart,passwdLength,0);
  password:=generatePassword(passwdStart,passwdLength);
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

                
