unit day6;

{$mode objfpc}{$H+}
{$MODESWITCH ADVANCEDRECORDS}
{$modeswitch TypeHelpers}
interface

uses
  Classes, SysUtils,  aocPuzzle,LazLogger,ExtCtrls,Graphics,arrayUtils;
type


  { TNodeConnection }

  TNodeConnection = class(TInterfacedObject)
  private
  fId:integer;
  fConnections:TIntArray;
  fDistances:TIntArray;
  public
  constructor create(id_:integer);
  procedure addConnection(connection_:Integer);
  procedure addDistance(distance_:Integer);
  property id:integer read fId;
  property connections:TIntArray read fConnections;
  property distances:TIntArray read fDistances;
  end;

  TNodeConnections = array of TNodeConnection;

  { TNodeConnectionsHelper }

  TNodeConnectionsHelper = type helper for TNodeConnections
  function size: integer;
  function push(element:TNodeConnection):integer;
  function indexOf(element:integer):integer;
  procedure clear;
  end;


  { TDaySix}
  TDaySix = class(TAocPuzzle)
  private
  function getNodeConnections:TNodeConnections;
  function findDistances(start_:integer;nodeConnections_:TNodeConnections):TPointArray;
  function allDistancesTheSame(distances_:TIntArray):Boolean;
  public
  constructor create(filename:string; paintbox_:TPaintbox = nil);
  procedure runPartOne; override;
  procedure runPartTwo; override;
  end;

implementation

{ TNodeConnection }

constructor TNodeConnection.create(id_: integer);
begin
  fId:=id_;
end;

procedure TNodeConnection.addConnection(connection_: Integer);
begin
  if (fConnections.indexOf(connection_) = -1) then fConnections.push(connection_);
end;

procedure TNodeConnection.addDistance(distance_: Integer);
begin
  fDistances.push(distance_);
end;

{ TNodeConnectionsHelper }

function TNodeConnectionsHelper.size: integer;
begin
result:=length(self);
end;

function TNodeConnectionsHelper.push(element: TNodeConnection): integer;
begin
insert(element,self,length(self));
result:=self.size;
end;

//Finds the index of the NodeConnection with the specified id
function TNodeConnectionsHelper.indexOf(element: integer): integer;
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

procedure TNodeConnectionsHelper.clear;
begin
setLength(self,0);
end;

{ TDaySix }

//Record each node id along with all the other nodes it's connected to
function TDaySix.getNodeConnections: TNodeConnections;
var
  index,connIndex,newNodeIndex,connectedNodeIndex:integer;
  nodeAndConnections,connections:TStringArray;
  nodeId:integer;
  newNode,connectedNode:TNodeConnection;
begin
result:=TNodeConnections.create;
for index:=0 to pred(puzzleInputLines.size) do
  begin
  //Split on '-' gives the node (left) and the list of connections (right)
  nodeAndConnections:=puzzleInputLines[index].Split('-');
  nodeId:=nodeAndConnections[0].ToInteger;
  newNodeIndex:=result.indexOf(nodeId);
  if newNodeIndex > -1 then newNode:=result[newNodeIndex]
  else
    begin
    newNode:= TNodeConnection.create(nodeId);
    result.push(newNode);
    end;
  connections:=nodeAndConnections[1].Split(',');
  for connIndex:=0 to pred(connections.size) do
    begin
    newNode.addConnection(connections[connIndex].ToInteger);
    connectedNodeIndex:= result.indexOf(connections[connIndex].ToInteger);
    if connectedNodeIndex > -1
    then connectedNode:=result[connectedNodeIndex]
    else
      begin
      connectedNode:=TNodeConnection.create(connections[connIndex].ToInteger);
      result.push(connectedNode);
      end;
    connectedNode.addConnection(nodeId);
    end;
  end;
end;

function TDaySix.findDistances(start_:integer;nodeConnections_:TNodeConnections): TPointArray;
var
  queue:TPointArray;
  currentItem:TPoint;
  linkedNodeIndex:integer;
  nodeConn:TNodeConnection;
begin
  queue:=TPointArray.create;
  result:=TPointArray.create;
  queue.push(TPoint.Create(0,start_));
  while (queue.size > 0) do
    begin
    currentItem:=queue.popLeft; //x = distance, y = nodeId
    if (result.indexOfX(currentItem.Y) > -1) then continue;
    //Find the item and its connections
    nodeConn:=nodeConnections_[nodeConnections_.indexOf(currentItem.Y)];
    result.push(TPoint.Create(currentItem.Y,currentItem.X));
    for linkedNodeIndex:=0 to pred(nodeConn.connections.size) do
      queue.push(TPoint.Create(currentItem.X + 1,nodeConn.connections[linkedNodeIndex]));
    end;
end;

function TDaySix.allDistancesTheSame(distances_: TIntArray): Boolean;
var
  index:integer;
  val:integer;
begin
  result:=true;
  val:=distances_[0];
  for index:=0 to pred(distances_.size) do
    if (distances_[index] <> val) then
    begin
    result:=false;
    exit;
    end;
end;

constructor TDaySix.create(filename:string;paintbox_:TPaintbox);
begin
inherited create(filename,'Day 6',paintbox_);
//parent loads the file as a string and converts to string array;
end;

procedure TDaySix.runPartOne;
var
  nodeConnections,cornerNodes:TNodeConnections;
  index,distanceIndex:integer;
  distances:TPointArray;
  linkedNode:TNodeConnection;
begin
  results.Clear;
  cornerNodes:=TNodeConnections.create;
  nodeConnections:=getNodeConnections;
  for index:=0 to pred(nodeConnections.size) do
    if nodeConnections[index].connections.size = 2 then
      cornerNodes.push(nodeConnections[index]);
  for index:=0 to pred(cornerNodes.size) do
    begin
    distances:=findDistances(cornerNodes[index].id,nodeConnections);
    for distanceIndex:=0 to pred(distances.size) do
      begin
      linkedNode:=nodeConnections[nodeConnections.indexOf(distances[distanceIndex].X)];
      linkedNode.addDistance(distances[distanceIndex].Y);
      end;
    end;
  //Now see which nodes have all distances the same.
  for index:=0 to pred(nodeConnections.size) do
    begin
    if (allDistancesTheSame(nodeConnections[index].distances)) then
      results.add(nodeConnections[index].id.ToString+' may be the centre node');
    end;
end;

procedure TDaySix.runPartTwo;
begin
  results.Clear;
end;


end.

                
