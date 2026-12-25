program nbody; {$mode objfpc}{$H+}{$minfpconstprec 64}
uses SysUtils, btimer;
type
  TBody = record x,y,z,vx,vy,vz,mass: Double; end;
  TBodies = array of TBody;
function energy(var b: TBodies): Double;
var i,j: Int64; dx,dy,dz: Double;
begin
  Result := 0;
  for i := 0 to High(b) do begin
    Result := Result + 0.5*b[i].mass*(b[i].vx*b[i].vx+b[i].vy*b[i].vy+b[i].vz*b[i].vz);
    for j := i+1 to High(b) do begin
      dx := b[i].x-b[j].x; dy := b[i].y-b[j].y; dz := b[i].z-b[j].z;
      Result := Result - b[i].mass*b[j].mass/Sqrt(dx*dx+dy*dy+dz*dz);
    end;
  end;
end;
procedure advance(var b: TBodies; dt: Double);
var i,j,n: Int64; dx,dy,dz,d2,mag: Double;
begin
  n := Length(b);
  for i := 0 to n-1 do for j := i+1 to n-1 do begin
    dx := b[i].x-b[j].x; dy := b[i].y-b[j].y; dz := b[i].z-b[j].z;
    d2 := dx*dx+dy*dy+dz*dz; mag := dt/(d2*Sqrt(d2));
    b[i].vx := b[i].vx - dx*b[j].mass*mag; b[i].vy := b[i].vy - dy*b[j].mass*mag; b[i].vz := b[i].vz - dz*b[j].mass*mag;
    b[j].vx := b[j].vx + dx*b[i].mass*mag; b[j].vy := b[j].vy + dy*b[i].mass*mag; b[j].vz := b[j].vz + dz*b[i].mass*mag;
  end;
  for i := 0 to n-1 do begin b[i].x += dt*b[i].vx; b[i].y += dt*b[i].vy; b[i].z += dt*b[i].vz; end;
end;
procedure main;
var b: TBodies; i,s: Int64; t: Double;
begin
  SetLength(b,5);
  for i := 0 to 4 do begin
    b[i].x := i*1.1; b[i].y := i*0.7-1.0; b[i].z := i*0.3+0.5;
    b[i].vx := 0.01*i; b[i].vy := -0.02*i; b[i].vz := 0.005; b[i].mass := 1.0+i*0.5;
  end;
  t := MarkTime;
  for s := 0 to 500000-1 do advance(b, 0.001);
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', energy(b):0:12);
end;
begin main; end.
