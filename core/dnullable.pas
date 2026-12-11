(*
  Duall Sistemas, Nullable Types Unit

  Copyright (C) 2014 Silvio Clecio

  See the file LICENSE.txt, included in this distribution,
  for details about the copyright.

  This library is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
*)

unit dNullable;

{$i dopf.inc}

interface

uses
  Classes, SysUtils;

type
  { TdNullableValue }

  { Base class of every nullable wrapper: it carries the HasValue flag the
    mapping reads and writes. The entity owns its wrappers (see the
    ownership contract in the README); the mapping treats a nil wrapper as
    NULL, so a missing one never blocks the write. }
  TdNullableValue = class(TPersistent)
  private
    FHasValue: Boolean;
  public
    { Drops the value: HasValue := False and the stored value is zeroed,
      so a wrapper reads back deterministic after Clear. }
    procedure Clear; virtual;
  published
    property HasValue: Boolean read FHasValue write FHasValue;
  end;

  { TdNullable }

  { Generic nullable wrapper. The Value property sits in the public
    section because FPC cannot publish a property whose type is the
    generic parameter; every published specialization below re-publishes
    it (a visibility re-declaration), which is what the TypInfo mapping
    reads. Assigning Value marks the wrapper as having a value. }
  generic TdNullable<T> = class(TdNullableValue)
  private
    FValue: T;
    procedure SetValue(AValue: T);
  public
    constructor Create; overload;
    constructor Create(AValue: T); overload;
    procedure Clear; override;
    property Value: T read FValue write SetValue;
  end;

  { Published specializations - one per mapped DB kind: Integer, Int64,
    Boolean, Double, string and the date/time family. The mapping
    recognizes a nullable property by InheritsFrom(TdNullableValue) and
    dispatches on the published Value property kind. }

  TdNullableInt = class(specialize TdNullable<Integer>)
  published
    property Value;
  end;

  TdNullableInt64 = class(specialize TdNullable<Int64>)
  published
    property Value;
  end;

  TdNullableBool = class(specialize TdNullable<Boolean>)
  published
    property Value;
  end;

  TdNullableFloat = class(specialize TdNullable<Double>)
  published
    property Value;
  end;

  TdNullableStr = class(specialize TdNullable<string>)
  published
    property Value;
  end;

  TdNullableDateTime = class(specialize TdNullable<TDateTime>)
  published
    property Value;
  end;

  TdNullableDate = class(specialize TdNullable<TDate>)
  published
    property Value;
  end;

  TdNullableTime = class(specialize TdNullable<TTime>)
  published
    property Value;
  end;

implementation

procedure TdNullableValue.Clear;
begin
  FHasValue := False;
end;

procedure TdNullable.SetValue(AValue: T);
begin
  FValue := AValue;
  FHasValue := True;
end;

procedure TdNullable.Clear;
begin
  inherited Clear;
  FValue := Default(T);
end;

constructor TdNullable.Create;
begin
  inherited Create;
  FValue := Default(T);
end;

constructor TdNullable.Create(AValue: T);
begin
  inherited Create;
  SetValue(AValue);
end;

end.
