program demo1;

{$mode objfpc}{$H+}

uses
  dbutils, personobjs;

var
  person: TPerson;
  opf: TPersonOpf;
begin
  person := TPerson.Create;
  opf := TPersonOpf.Create;
  try
//    person.Name := 'Albert Einstein';
    WriteLn('Trying to insert a record without validating it ...');
    dbutils.con.StartTransaction; // strict default: the write needs one
    try
      opf.Add(person);
      opf.Commit;
    except
      dbutils.con.Rollback;
      raise;
    end;
    WriteLn('Done.');
  finally
    person.Free;
    opf.Free;
  end;

  ReadLn;
end.

