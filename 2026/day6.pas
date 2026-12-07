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
  fCoords:TPoint;
  public
  constructor create(id_:integer);
  procedure addConnection(connection_:Integer);
  procedure addDistance(distance_:Integer);
  property id:integer read fId;
  property connections:TIntArray read fConnections;
  property distances:TIntArray read fDistances;
  property coords:TPoint read fCoords write fCoords;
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
  function getCornerNodes(allNodes_:TNodeConnections):TNodeConnections;
  function findDistancesFromAllCorners(cornerNodes_,allNodes:TNodeConnections):TNodeConnections;
  function getCentreNode(allNodes_:TNodeConnections):TNodeConnection;
  function findDistancesFromSingleCorner(start_:integer;nodeConnections_:TNodeConnections):TPointArray;
  function findDistancesBetweenNodes(start_,end_:integer;nodeConnections_:TNodeConnections):integer;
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

function TDaySix.getCornerNodes(allNodes_: TNodeConnections): TNodeConnections;
var
  index:integer;
begin
  result:=TNodeConnections.create;
  for index:=0 to pred(allNodes_.size) do
    if allNodes_[index].connections.size = 2 then
      result.push(allNodes_[index]);
end;

function TDaySix.findDistancesFromAllCorners(cornerNodes_,
  allNodes: TNodeConnections): TNodeConnections;
var
  index,distanceIndex:integer;
  linkedNode:TNodeConnection;
  distances:TPointArray;
begin
  for index:=0 to pred(cornerNodes_.size) do
  begin
  distances:=findDistancesFromSingleCorner(cornerNodes_[index].id,allNodes);
  for distanceIndex:=0 to pred(distances.size) do
    begin
    linkedNode:=allNodes[allNodes.indexOf(distances[distanceIndex].X)];
    linkedNode.addDistance(distances[distanceIndex].Y);
    end;
  end;
  result:=allNodes;
end;

function TDaySix.getCentreNode(allNodes_: TNodeConnections): TNodeConnection;
var
  index:integer;
begin
  result:=nil;
  for index:=0 to pred(allNodes_.size) do
    if (allDistancesTheSame(allNodes_[index].distances)) then
    begin
    result:=allNodes_[index];
    exit;
    end;
end;

function TDaySix.findDistancesFromSingleCorner(start_:integer;nodeConnections_:TNodeConnections): TPointArray;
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

function TDaySix.findDistancesBetweenNodes(start_, end_: integer;
  nodeConnections_: TNodeConnections): integer;
var
  queue:TPointArray;
  currentItem:TPoint;
  linkedNodeIndex:integer;
  nodeConn:TNodeConnection;
  visited:TPointArray;
begin
  queue:=TPointArray.create;
  visited:=TPointArray.create;
  queue.push(TPoint.Create(0,start_));
  while (queue.size > 0) do
    begin
    currentItem:=queue.popLeft; //x = distance, y = nodeId
    if (visited.indexOfX(currentItem.Y) > -1) then continue;
    //Find the item and its connections
    nodeConn:=nodeConnections_[nodeConnections_.indexOf(currentItem.Y)];
    visited.push(TPoint.Create(currentItem.Y,currentItem.X));
    if (currentItem.Y = end_) then
    begin
    result:=currentItem.X;
    end;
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
begin
  results.Clear;
  nodeConnections:=getNodeConnections;
  cornerNodes:=getCornerNodes(nodeConnections);
  nodeConnections:=findDistancesFromAllCorners(cornerNodes,nodeConnections);
  results.add(getCentreNode(nodeConnections).id.toString+' is the centre node');
end;

procedure TDaySix.runPartTwo;
var
  nodeConnections,cornerNodes:TNodeConnections;
  knownPositions:TPointArray;
  index,overlapIndex,distanceToTarget,xOffset,yOffset,xOffsetMultiplier,yOffsetMultiplier:integer;
  pointsWhereTargetCouldBe,overlappingPoints:TPointArray;
  currentPoint:TPoint;

  done:boolean;
begin
  results.Clear;
  pointsWhereTargetCouldBe:=TPointArray.create;
  overlappingPoints:=TPointArray.create;
  nodeConnections:=getNodeConnections;
  cornerNodes:=getCornerNodes(nodeConnections);
  nodeConnections:=findDistancesFromAllCorners(cornerNodes,nodeConnections);
  knownPositions:=TPointArray.create;
  //knownPositions.push(TPoint.Create(11,20)); //node id 1
  //knownPositions.push(TPoint.Create(10,22)); //node id 2
  //knownPositions.push(TPoint.Create(12,20));
  knownPositions.push(TPoint.Create(47,30)); //node id 1
  knownPositions.push(TPoint.Create(29,59)); //node id 2
  knownPositions.push(TPoint.Create(56,35));
  //Distances between known points and 2026
  for index:=0 to pred(knownPositions.size) do
    begin
    //distanceToTarget:=findDistancesBetweenNodes(index+1,2026,nodeConnections);
    distanceToTarget:=findDistancesBetweenNodes(index+1,2026,nodeConnections);
    results.add('distance from '+(index+1).toString+' to node 2026 is '+distanceToTarget.ToString);
    //For each of these we need to create a list of points where 2026 could be.
    //at one extreme it'll be knownNode.x - distanceToTarget
    //xOffset goes from known.x - distanceToTarget to known.x + distanceToTarget
    xOffsetMultiplier:=1;
    yOffsetMultiplier:=1;
    xOffset:=0;
    yOffset:=distanceToTarget * -1;
    results.add('possible locations of 2026');
    repeat
    currentPoint:=TPoint.Create(knownPositions[index].X + xOffset,knownPositions[index].Y + yOffset);
    results.Add(currentPoint.X.tostring+':'+currentPoint.Y.ToString);
    if (pointsWhereTargetCouldBe.indexOf(currentPoint) > -1)
       then overlappingPoints.push(currentPoint);
    pointsWhereTargetCouldBe.push(currentPoint);
    xOffset:=xOffset + (1 * xOffsetMultiplier);
    yOffset:=yOffset + (1 * yOffsetMultiplier);
    if (yOffset = 0)then xOffsetMultiplier:= (xOffsetMultiplier * -1);
    if (xOffset = 0)then yOffsetMultiplier:= (yOffsetMultiplier * -1);
    done:=yOffset = distanceToTarget * -1;
    until done;
    end;
  results.Add('---Overlaps---');
  //Now look at overlapping points and see if any entry appears three times
  for index:=0 to pred(overlappingPoints.size) do
    results.add(overlappingPoints[index].X.ToString+':'+overlappingPoints[index].Y.ToString);
  repeat
  currentPoint:=overlappingPoints.popLeft;
  for index:=0 to pred(overlappingPoints.size) do
    begin
    if (overlappingPoints[index] = currentPoint) then
       results.add('Possible position of target '+currentPoint.X.toString+':'+currentPoint.Y.ToString);
    end;
  until (overlappingPoints.size < 3);
end;


end.

                
