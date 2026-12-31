program RelationsDemo;

{$mode objfpc}{$H+}

uses
  dOpf, dSQLdbBroker, sysutils, SQLdb, sqlite3conn, dOpfRelations, fgl,
  Classes, Contnrs;

type

  TPerson = class;
  TOrder = class;
  TProfile = class;
  TOrderItem = class;

  // Entities
  { TOrderItem }
  TOrderItem = class(TdRelationalEntity)
  private
    FId: Int64;
    FOrderId: Int64;
    FProductName: string;
    FQuantity: Integer;
    FPrice: Double;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;

    function GetOrder: TOrder;
  published
    property Id: Int64 read FId write FId;
    // the property spells the column: the column is the lowercased
    // property name, and the relation declaration's foreign key is the
    // same name the key propagation looks the property up by
    property Order_Id: Int64 read FOrderId write FOrderId;
    // like Order_Id above: the property spells the column
    property Product_Name: string read FProductName write FProductName;
    property Quantity: Integer read FQuantity write FQuantity;
    property Price: Double read FPrice write FPrice;
  end;

  // Typed relation collections (TFPGObjectList): iterating them needs no
  // casts and no SafeCast scaffolding
  TOrderItemList = specialize TFPGObjectList<TOrderItem>;

  { TOrder }
  TOrder = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: Int64;
    FAmount: Double;
    FOrderDate: TDateTime;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;

    function GetPerson: TPerson;
    function GetOrderItems: TOrderItemList;
  published
    property Id: Int64 read FId write FId;
    property Person_Id: Int64 read FPersonId write FPersonId;
    property Amount: Double read FAmount write FAmount;
    property Order_Date: TDateTime read FOrderDate write FOrderDate;
  end;

  TOrderList = specialize TFPGObjectList<TOrder>;

  { TProfile }
  TProfile = class(TdRelationalEntity)
  private
    FId: Int64;
    FPersonId: Int64;
    FBio: string;
    FAvatar: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;

    function GetPerson: TPerson;
  published
    property id: Int64 read FId write FId;
    property Person_Id: Int64 read FPersonId write FPersonId;
    property Bio: string read FBio write FBio;
    property Avatar: string read FAvatar write FAvatar;
  end;

  { TPerson }
  TPerson = class(TdRelationalEntity)
  private
    FId: Integer;
    FName: string;
    FEmail: string;
  public
    procedure ConfigureRelations({%H-}ARelations: TdRelationList); override;
    // Procedures for convenient access to relation data
    function GetOrders: TOrderList;
    function GetProfile: TProfile;
  published
    property id: Integer read FId write FId;
    property Name: string read FName write FName;
    property Email: string read FEmail write FEmail;
  end;

  // Types of the OPF
  TPersonOpf = specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TPerson>;
  TOrderOpf = specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TOrder>;
  TProfileOpf = specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TProfile>;
  TOrderItemOpf = specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TOrderItem>;

  { TCascadeDemo - the scopes RunInTransaction runs: TdTransactionProc is
    "procedure of object", so the delete walks are methods of this helper,
    not nested procedures. DoCascadeDelete deletes the whole graph behind
    person 1 (the cascade reads the database, deletes depth-first - items,
    orders, profile - and removes the person last);
    DoCascadeDeleteAndFail walks the same graph and raises right after it:
    the wrapper rolls every delete back and re-raises, which is the
    atomicity the wrapper exists for }
  TCascadeDemo = class
  private
    FPersonOpf: TPersonOpf;
  public
    constructor Create;
    destructor Destroy; override;
    procedure LoadPerson1;
    procedure DoCascadeDelete;
    procedure DoCascadeDeleteAndFail;
  end;

var
  _con: TdSQLdbConnector = nil;

// Connect to DB
function GetConnection: TdSQLdbConnector;
begin
  if not Assigned(_con) then
  begin
    _con := TdSQLdbConnector.Create(nil);
    _con.Logger.Active := True;
    _con.Logger.FileName := 'RELATIONS_OUTPUT.LOG';
    _con.Driver := 'sqlite3';
    _con.Database := 'relations_demo.sqlite3';
    // SQLite enforces foreign keys only when the connection asks for it:
    // the caller's explicit decision, never the library's. The connect
    // param is applied outside every transaction, where the pragma would
    // be a no-op. The enforced keys are what make the cascade demo
    // honest: the transaction wrapper is the only thing standing between
    // a mid-failure and a half-deleted graph
    (_con.Broker.Connection as TSQLConnection).Params.Text :=
      'foreign_keys=ON';
  end;
  Result := _con;
end;

{ TPerson }

procedure TPerson.ConfigureRelations(ARelations: TdRelationList);
begin
  // The Person has a lot of orders (One-to-Many)
  HasMany('Orders', TOrder, 'orders', 'person_id', 'id');

  // A Person has one profile (One-to-One)
  HasOne('Profile', TProfile, 'profiles', 'person_id', 'id');
end;

function TPerson.GetOrders: TOrderList;
var
  PersonOpf: TPersonOpf;
  RawList: TObjectList;
begin
  PersonOpf := TPersonOpf.Create(GetConnection, 'person');
  try
    // GetRelatedObjectListForEntity returns a caller-owned copy: free it
    // after building the typed view
    RawList := PersonOpf.GetRelatedObjectListForEntity(Self, 'Orders');
    try
      Result := specialize TdGRelatedObjectHelper<TOrder>.SafeCastList(RawList);
    finally
      RawList.Free;
    end;
  finally
    PersonOpf.Free;
  end;
end;

function TPerson.GetProfile: TProfile;
var
  PersonOpf: TPersonOpf;
  RelatedObject: TObject;
begin
  PersonOpf := TPersonOpf.Create(GetConnection, 'person');
  try
    RelatedObject := PersonOpf.GetRelatedObjectForEntity(Self, 'Profile');
    Result := specialize TdGRelatedObjectHelper<TProfile>.SafeCast(RelatedObject);
  finally
    PersonOpf.Free;
  end;
end;

{ TOrder }

procedure TOrder.ConfigureRelations(ARelations: TdRelationList);
begin
  // The Order belongs to a Person (Many-to-One)
  BelongsTo('Person', TPerson, 'person', 'id', 'person_id');

  // The Order has many elements (One-to-Many)
  HasMany('OrderItems', TOrderItem, 'order_items', 'order_id', 'id');
end;

function TOrder.GetPerson: TPerson;
var
  OrderOpf: TOrderOpf;
  RelatedObject: TObject;
begin
  OrderOpf := TOrderOpf.Create(GetConnection, 'orders');
  try
    RelatedObject := OrderOpf.GetRelatedObjectForEntity(Self, 'Person');
    Result := specialize TdGRelatedObjectHelper<TPerson>.SafeCast(RelatedObject);
  finally
    OrderOpf.Free;
  end;
end;

function TOrder.GetOrderItems: TOrderItemList;
var
  OrderOpf: TOrderOpf;
  RawList: TObjectList;
begin
  OrderOpf := TOrderOpf.Create(GetConnection, 'orders');
  try
    // caller-owned copy, freed after the typed view is built
    RawList := OrderOpf.GetRelatedObjectListForEntity(Self, 'OrderItems');
    try
      Result := specialize TdGRelatedObjectHelper<TOrderItem>.SafeCastList(RawList);
    finally
      RawList.Free;
    end;
  finally
    OrderOpf.Free;
  end;
end;

{ TProfile }

procedure TProfile.ConfigureRelations(ARelations: TdRelationList);
begin
  // Profile belongs Person (One-to-One reverse relation)
  BelongsTo('Person', TPerson, 'person', 'id', 'person_id');
end;

function TProfile.GetPerson: TPerson;
var
  ProfileOpf: TProfileOpf;
  RelatedObject: TObject;
begin
  ProfileOpf := TProfileOpf.Create(GetConnection, 'profiles');
  try
    RelatedObject := ProfileOpf.GetRelatedObjectForEntity(Self, 'Person');
    Result := specialize TdGRelatedObjectHelper<TPerson>.SafeCast(RelatedObject);
  finally
    ProfileOpf.Free;
  end;
end;

{ TOrderItem }

procedure TOrderItem.ConfigureRelations(ARelations: TdRelationList);
begin
  // OrderItem belongs Order (Many-to-One)
  BelongsTo('Order', TOrder, 'orders', 'id', 'order_id');
end;

function TOrderItem.GetOrder: TOrder;
var
  OrderItemOpf: specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TOrderItem>;
  RelatedObject: TObject;
begin
  OrderItemOpf := specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TOrderItem>.Create(GetConnection, 'order_items');
  try
    RelatedObject := OrderItemOpf.GetRelatedObjectForEntity(Self, 'Order');
    Result := specialize TdGRelatedObjectHelper<TOrder>.SafeCast(RelatedObject);
  finally
    OrderItemOpf.Free;
  end;
end;

{ TCascadeDemo }

constructor TCascadeDemo.Create;
begin
  inherited Create;
  FPersonOpf := TPersonOpf.Create(GetConnection, 'person');
end;

destructor TCascadeDemo.Destroy;
begin
  FreeAndNil(FPersonOpf);
  inherited Destroy;
end;

procedure TCascadeDemo.LoadPerson1;
begin
  FPersonOpf.Entity.Id := 1;
  if not FPersonOpf.Get then
    raise Exception.Create('Person 1 is not in the database.');
end;

procedure TCascadeDemo.DoCascadeDelete;
begin
  LoadPerson1;
  // the argument-less facade: the walk reads the database, deletes
  // depth-first and removes the owner row last
  FPersonOpf.DeleteWithCascade;
end;

procedure TCascadeDemo.DoCascadeDeleteAndFail;
begin
  DoCascadeDelete;
  // the cascade succeeded; the caller's own rule did not - the wrapper
  // must take every delete back
  raise Exception.Create('the business rule failed after the cascade');
end;

// The row count of one table: the state reporter of the cascade demo
function CountRows(const ATableName: string): Int64;
var
  qry: TdSQLdbQuery;
begin
  qry := TdSQLdbQuery.Create(GetConnection);
  try
    qry.SQL.Text := 'SELECT COUNT(*) FROM ' + ATableName;
    qry.Open;
    Result := qry.Fields[0].AsLargeInt;
  finally
    qry.Free;
  end;
end;

// The shape of the graph the cascade demo works on
procedure WriteGraphState;
begin
  WriteLn('  person rows: ', CountRows('person'),
    ', profiles: ', CountRows('profiles'),
    ', orders: ', CountRows('orders'),
    ', order_items: ', CountRows('order_items'));
end;

// Cascaded delete under an explicit transaction scope: RunInTransaction
// commits the whole graph delete on success and rolls every delete back
// when the scope fails - the cascade itself runs no transaction
// management (the README documents that)
procedure DemonstrateCascadeDelete;
var
  Demo: TCascadeDemo;
begin
  WriteLn('');
  WriteLn('=== Demonstrating Cascaded Delete in a Transaction ===');

  Demo := TCascadeDemo.Create;
  try
    WriteLn('Before:');
    WriteGraphState;

    // Scope 1 - the delete runs, the caller fails right after it: the
    // wrapper rolls every delete back and re-raises the failure
    WriteLn('Scope 1: a cascade whose caller fails right after it...');
    try
      GetConnection.RunInTransaction(@Demo.DoCascadeDeleteAndFail);
      WriteLn('  NOT REACHED: the failure must have raised.');
      ExitCode := 1;
    except
      on E: Exception do
        WriteLn('  raised and rolled back (', E.ClassName, ': ', E.Message, ')');
    end;
    WriteLn('After the rollback:');
    WriteGraphState;

    // Scope 2 - the same walk without the failure: the wrapper commits
    WriteLn('Scope 2: the same cascade that succeeds...');
    GetConnection.RunInTransaction(@Demo.DoCascadeDelete);
    WriteLn('After the commit:');
    WriteGraphState;
  finally
    Demo.Free;
  end;
end;

// Procedure to create tables
procedure CreateTables;
var
  con: TdSQLdbConnector;
  qry: TdSQLdbQuery;
begin
  con := GetConnection;
  qry := TdSQLdbQuery.Create(con);
  try
    con.Connect;
    con.StartTransaction; // strict default: the DDL runs in an explicit one

    // Create tables
    WriteLn('Creating tables...');

    // Table person
    qry.SQL.Text :=
      'CREATE TABLE IF NOT EXISTS person (' +
      '  id INTEGER PRIMARY KEY AUTOINCREMENT,' +
      '  name VARCHAR(100) NOT NULL,' +
      '  email VARCHAR(255) UNIQUE' +
      ')';
    qry.Execute;

    // Table profiles
    qry.SQL.Text :=
      'CREATE TABLE IF NOT EXISTS profiles (' +
      '  id INTEGER PRIMARY KEY AUTOINCREMENT,' +
      '  person_id INTEGER NOT NULL,' +
      '  bio TEXT,' +
      '  avatar VARCHAR(255),' +
      '  FOREIGN KEY (person_id) REFERENCES person(id) ON DELETE CASCADE' +
      ')';
    qry.Execute;

    // Table orders
    qry.SQL.Text :=
      'CREATE TABLE IF NOT EXISTS orders (' +
      '  id INTEGER PRIMARY KEY AUTOINCREMENT,' +
      '  person_id INTEGER NOT NULL,' +
      '  amount DECIMAL(10,2),' +
      '  order_date DATETIME DEFAULT CURRENT_TIMESTAMP,' +
      '  FOREIGN KEY (person_id) REFERENCES person(id) ON DELETE CASCADE' +
      ')';
    qry.Execute;

    // Table order_items
    qry.SQL.Text :=
      'CREATE TABLE IF NOT EXISTS order_items (' +
      '  id INTEGER PRIMARY KEY AUTOINCREMENT,' +
      '  order_id INTEGER NOT NULL,' +
      '  product_name VARCHAR(255) NOT NULL,' +
      '  quantity INTEGER NOT NULL,' +
      '  price DECIMAL(10,2) NOT NULL,' +
      '  FOREIGN KEY (order_id) REFERENCES orders(id) ON DELETE CASCADE' +
      ')';
    qry.Execute;

    qry.Apply;
    WriteLn('Tables created successfully.');

  finally
    qry.Free;
  end;
end;

// Clear the tables, so a rerun of the demo starts fresh (person.email
// is UNIQUE: a second FillTestData over old data would fail)
procedure ClearTables;
var
  con: TdSQLdbConnector;
  qry: TdSQLdbQuery;
begin
  con := GetConnection;
  qry := TdSQLdbQuery.Create(con);
  try
    con.StartTransaction; // strict default: the writes need one
    qry.SQL.Text := 'DELETE FROM order_items';
    qry.Execute;
    qry.SQL.Text := 'DELETE FROM orders';
    qry.Execute;
    qry.SQL.Text := 'DELETE FROM profiles';
    qry.Execute;
    qry.SQL.Text := 'DELETE FROM person';
    qry.Execute;
    // reset the AUTOINCREMENT counters, so the demo's reads by key see
    // the same keys on every run
    qry.SQL.Text :=
      'DELETE FROM sqlite_sequence WHERE name IN ' +
      '(''person'', ''profiles'', ''orders'', ''order_items'')';
    qry.Execute;
    qry.Apply; // commits
  finally
    qry.Free;
  end;
end;

// Fill test data
procedure FillTestData;
var
  personOpf: TPersonOpf;
  orderOpf: TOrderOpf;
  profileOpf: TProfileOpf;
  itemOpf: TOrderItemOpf;
  personId: Int64;
begin
  WriteLn('Filling test data...');

  // Create person
  personOpf := TPersonOpf.Create(GetConnection, 'person');
  try
    GetConnection.StartTransaction; // strict default: the writes need one
    personOpf.Entity.Id := 0;
    personOpf.Entity.Name := 'John Doe';
    personOpf.Entity.Email := 'john.doe@example.com';
    personOpf.Add;
    personOpf.Apply;

    personId := personOpf.Entity.Id; // Add read the generated key back

    // Create profile
    profileOpf := TProfileOpf.Create(GetConnection, 'profiles');
    try
      GetConnection.StartTransaction; // strict default: the writes need one
      profileOpf.Entity.Person_Id := personId;
      profileOpf.Entity.Bio := 'Software developer and Pascal enthusiast';
      profileOpf.Entity.Avatar := 'avatar1.jpg';
      profileOpf.Add;
      profileOpf.Apply;
    finally
      profileOpf.Free;
    end;

    // Create orders
    orderOpf := TOrderOpf.Create(GetConnection, 'orders');
    try
      GetConnection.StartTransaction; // strict default: the writes need one
      // First order
      orderOpf.Entity.Person_Id := personId;
      orderOpf.Entity.Amount := 99.99;
      orderOpf.Entity.Order_Date := Now;
      orderOpf.Add;

      // Second order - creating a new instance
      orderOpf.Entity.Id := 0;
      orderOpf.Entity.Person_Id := personId;
      orderOpf.Entity.Amount := 149.50;
      orderOpf.Entity.Order_Date := Now;
      orderOpf.Add;

      orderOpf.Apply;
    finally
      orderOpf.Free;
    end;

    // Create the order items: the grandchildren the cascade deletes
    // before the orders themselves
    itemOpf := TOrderItemOpf.Create(GetConnection, 'order_items');
    try
      GetConnection.StartTransaction; // strict default: the writes need one
      // The first order buys two
      itemOpf.Entity.Order_Id := 1;
      itemOpf.Entity.Product_Name := 'Laptop stand';
      itemOpf.Entity.Quantity := 1;
      itemOpf.Entity.Price := 24.90;
      itemOpf.Add;

      itemOpf.Entity.Id := 0;
      itemOpf.Entity.Order_Id := 1;
      itemOpf.Entity.Product_Name := 'USB-C hub';
      itemOpf.Entity.Quantity := 2;
      itemOpf.Entity.Price := 17.50;
      itemOpf.Add;

      // The second order buys one
      itemOpf.Entity.Id := 0;
      itemOpf.Entity.Order_Id := 2;
      itemOpf.Entity.Product_Name := 'Mechanical keyboard';
      itemOpf.Entity.Quantity := 1;
      itemOpf.Entity.Price := 89.00;
      itemOpf.Add;

      itemOpf.Apply;
    finally
      itemOpf.Free;
    end;
  finally
    personOpf.Free;
  end;

  WriteLn('Test data created successfully.');
end;

// Relation work demo
procedure DemonstrateRelations;
var
  personOpf: TPersonOpf;
  orders: TOrderList;
  profile: TProfile;
  aOrder: TOrder;
begin
  WriteLn('');
  WriteLn('=== Demonstrating Relations ===');

  personOpf := TPersonOpf.Create(GetConnection, 'person');
  try
    // Load person
    personOpf.Entity.Id := 1;
    if personOpf.Get then
    begin
      WriteLn('Person: ', personOpf.Entity.Name, ' (', personOpf.Entity.Email, ')');

      // Load profile (One-to-One)
      WriteLn('Loading profile...');
      profile := personOpf.Entity.GetProfile;
      if Assigned(profile) then
      begin
        WriteLn('Profile Bio: ', profile.Bio);
        WriteLn('Profile Avatar: ', profile.Avatar);
      end
      else
        WriteLn('No profile found.');

      // Load orders (One-to-Many): typed collection, no casts
      WriteLn('Loading orders...');
      orders := personOpf.Entity.GetOrders;
      if Assigned(orders) then
      try
        WriteLn('Orders count: ', orders.Count);
        for aOrder in orders do
          WriteLn('  Order #', aOrder.Id, ': ', FormatFloat('0.00', aOrder.Amount), ' on ',
            DateTimeToStr(aOrder.Order_Date));
      finally
        orders.Free;
      end;
    end
    else
      WriteLn('Person not found.');

  finally
    personOpf.Free;
  end;
end;

// Reverse relations demo
procedure DemonstrateReverseRelations;
var
  orderOpf: TOrderOpf;
  person: TPerson;
begin
  WriteLn('');
  WriteLn('=== Demonstrating Reverse Relations ===');

  orderOpf := TOrderOpf.Create(GetConnection, 'orders');
  try
    // Load order
    orderOpf.Entity.Id := 1;
    if orderOpf.Get then
    begin
      WriteLn('Order: #', orderOpf.Entity.Id, ' Amount: ', FormatFloat('0.00', orderOpf.Entity.Amount));

      // Get order owner (Many-to-One)
      WriteLn('Loading order owner...');
      person := orderOpf.Entity.GetPerson;
      if Assigned(person) then
      begin
        WriteLn('Order belongs to: ', person.Name, ' (', person.Email, ')');
        // DO NOT release the person.Free; since the object is managed by the cache
      end
      else
        WriteLn('No person found for this order.');
    end
    else
      WriteLn('Order not found.');

  finally
    orderOpf.Free;
  end;
end;

// Lazy loading demo
procedure DemonstrateLazyLoading;
var
  personOpf: TPersonOpf;
begin
  WriteLn('');
  WriteLn('=== Demonstrating Lazy Loading ===');

  personOpf := TPersonOpf.Create(GetConnection, 'person');
  try
    personOpf.Entity.Id := 1;
    if personOpf.Get then
    begin
      WriteLn('Person loaded: ', personOpf.Entity.Name);
      WriteLn('Relations are not loaded yet (lazy loading)');

      // Load all relations at once
      WriteLn('Loading all relations...');
      personOpf.LoadAllRelations;
      WriteLn('All relations loaded.');

      // Now you can access all relation without additional requests
      WriteLn('Accessing cached relations...');
      // ... Here we can use cached data
    end;
  finally
    personOpf.Free;
  end;
end;

// Main program
begin
  WriteLn('dOPF Relations Demo');
  WriteLn('==================');

  try
    // Initialization
    GetConnection;

    // Create tables
    CreateTables;

    // Clear previous data, so the demo is re-runnable
    ClearTables;

    // Fill test data
    FillTestData;

    // Relation work demo
    DemonstrateRelations;

    // Reverse relations demo
    DemonstrateReverseRelations;

    // Lazy loading demo
    DemonstrateLazyLoading;

    // Cascaded delete wrapped in a transaction (rollback, then commit)
    DemonstrateCascadeDelete;

    WriteLn('');
    WriteLn('Demo completed successfully!');

  except
    on E: Exception do
    begin
      WriteLn('Error: ', E.ClassName, ' - ', E.Message);
      ExitCode := 1;
    end;
  end;

  WriteLn('Press Enter to exit...');
  ReadLn;

  // Free
  FreeAndNil(_con);
end.
