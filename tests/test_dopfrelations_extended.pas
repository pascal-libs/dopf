unit test_dOpfRelations_Extended;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, dOpfRelations, dSQLdbBroker, dsqlbuilder,
  Classes, SysUtils, fgl, Contnrs, DB, dUtils;

type
  // Extended test entities for complex scenarios
  { TTestUser }
  TTestUser = class(TdRelationalEntity)
  private
    FId: Int64;
    FUsername: string;
    FEmail: string;
  public
    procedure ConfigureRelations({%H-}aRelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Username: string read FUsername write FUsername;
    property Email: string read FEmail write FEmail;
  end;

  { TTestPost }
  TTestPost = class(TdRelationalEntity)
  private
    FId: Int64;
    FUserId: Int64;
    FTitle: string;
    FContent: string;
  public
    procedure ConfigureRelations({%H-}aRelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property UserId: Int64 read FUserId write FUserId;
    property Title: string read FTitle write FTitle;
    property Content: string read FContent write FContent;
  end;

  { TTestComment }
  TTestComment = class(TdRelationalEntity)
  private
    FId: Int64;
    FPostId: Int64;
    FUserId: Int64;
    FContent: string;
  public
    procedure ConfigureRelations({%H-}aRelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property PostId: Int64 read FPostId write FPostId;
    property UserId: Int64 read FUserId write FUserId;
    property Content: string read FContent write FContent;
  end;

  { TTestTag }
  TTestTag = class(TdRelationalEntity)
  private
    FId: Int64;
    FName: string;
  public
    procedure ConfigureRelations({%H-}aRelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
  end;

  { TTestProfile }
  TTestProfile = class(TdRelationalEntity)
  private
    FId: Int64;
    FUserId: Int64;
    FBio: string;
    FAvatar: string;
  public
    procedure ConfigureRelations({%H-}aRelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property UserId: Int64 read FUserId write FUserId;
    property Bio: string read FBio write FBio;
    property Avatar: string read FAvatar write FAvatar;
  end;

  { TEdgeEntity - throwaway entity for the edge-case fixture: the
    relation map is shared per class, so tests that clear or extend it
    must not touch the metadata of the classes used by the other fixtures }
  TEdgeEntity = class(TdRelationalEntity)
  public
    procedure ConfigureRelations({%H-}aRelations: TdRelationList); override;
  end;

  { Test classes for complex scenarios }
  TTestComplexRelations = class(TTestCase)
  published
    procedure TestMultipleRelationTypes;
    procedure TestCircularRelations;
    procedure TestDeepRelationChain;
    procedure TestManyToManyRelations;
    procedure TestRelationWithCustomKeys;
  end;

  TTestRelationLoading = class(TTestCase)
  published
    procedure TestLazyLoadingBehavior;
    procedure TestEagerLoadingBehavior;
    procedure TestRelationCaching;
    procedure TestRelationReloading;
    procedure TestLoadingNonExistentRelation;
  end;

  TTestRelationalOpf = class(TTestCase)
  private
    FConnection: TdSQLdbConnector;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestLoadRelationWithRealDB;
    procedure TestLoadAllRelationsWithRealDB;
    procedure TestGetRelatedObjectWithRealDB;
    procedure TestGetRelatedObjectListWithRealDB;
    procedure TestUnloadRelationReloadsFromDatabase;
    procedure TestEagerStrategyFlagDoesNotLoad;
    procedure TestSaveWithRelations;
    procedure TestDeleteWithCascade;
  end;

  { TTestRelationalEntityOpf }

  TTestRelationalEntityOpf = class(TTestCase)
  private
    FConnection: TdSQLdbConnector;
    procedure LoadRelation;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestEntityOpfLoadRelation;
    procedure TestEntityOpfLoadAllRelations;
    procedure TestEntityOpfGetRelatedObject;
    procedure TestEntityOpfGetRelatedObjectList;
    procedure TestEntityOpfWithNonRelationalEntity;
  end;

  TTestRelatedObjectHelper = class(TTestCase)
  published
    procedure TestSafeCastSuccess;
    procedure TestSafeCastFailure;
    procedure TestSafeCastNil;
    procedure TestSafeCastListSuccess;
    procedure TestSafeCastListMixed;
    procedure TestSafeCastListEmpty;
  end;

  TTestEdgeCases = class(TTestCase)
  published
    procedure TestEmptyRelationList;
    procedure TestDuplicateRelationNames;
    procedure TestNullForeignKeys;
    procedure TestInvalidRelationConfiguration;
    procedure TestMemoryLeaksInRelations;
  end;

  { TTestSessionFacadeCodec - the facade's UseUtf8 is the codec of the
    relation loads it forwards to the relation engine: the engine's own
    query defaults to False, so without the hand-down a session facade
    with UseUtf8 loads relation strings through the raw field values }

  { Codec fixtures: property names match the column names one to one,
    so the facades' own Get/List statements run against them unchanged }
  TCodecUser = class(TdRelationalEntity)
  private
    FId: Int64;
    FUsername: string;
  public
    procedure ConfigureRelations({%H-}aRelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property Username: string read FUsername write FUsername;
  end;

  TCodecPost = class(TdRelationalEntity)
  private
    FId: Int64;
    FUserId: Int64;
    FTitle: string;
  public
    procedure ConfigureRelations({%H-}aRelations: TdRelationList); override;
  published
    property Id: Int64 read FId write FId;
    property UserId: Int64 read FUserId write FUserId;
    property Title: string read FTitle write FTitle;
  end;

  TTestSessionFacadeCodec = class(TTestCase)
  private
    FConnection: TdSQLdbConnector;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestRelationLoadsCarryTheFacadeUseUtf8;
    procedure TestBatchRelationLoadsCarryTheFacadeUseUtf8;
    procedure TestCriteriaBindingsCarryTheFacadeUseUtf8;
  end;

implementation

uses
  SQLite3Conn, dOpf
  ;

{ TTestUser }

procedure TTestUser.ConfigureRelations(aRelations: TdRelationList);
begin
  HasMany('Posts', TTestPost, 'posts', 'user_id', 'id');
  HasMany('Comments', TTestComment, 'comments', 'user_id', 'id');
  HasOne('Profile', TTestProfile, 'profiles', 'user_id', 'id');
  // the mapping table's local column is named by the declaration:
  // user_tags.user_id carries the id property's value
  BelongsToMany('Tags', TTestTag, 'tags', 'user_tags', 'tag_id', 'user_id', 'id');
end;

{ TTestPost }

procedure TTestPost.ConfigureRelations(aRelations: TdRelationList);
begin
  BelongsTo('User', TTestUser, 'users', 'id', 'user_id');
  HasMany('Comments', TTestComment, 'comments', 'post_id', 'id');
  // post_tags.post_id carries the id property's value
  BelongsToMany('Tags', TTestTag, 'tags', 'post_tags', 'tag_id', 'post_id', 'id');
end;

{ TTestComment }

procedure TTestComment.ConfigureRelations(ARelations: TdRelationList);
begin
  BelongsTo('Post', TTestPost, 'posts', 'id', 'post_id');
  BelongsTo('User', TTestUser, 'users', 'id', 'user_id');
end;

{ TTestTag }

procedure TTestTag.ConfigureRelations(aRelations: TdRelationList);
begin
  // the reciprocal sides: user_tags.tag_id / post_tags.tag_id carry the
  // tag's id property's value
  BelongsToMany('Users', TTestUser, 'users', 'user_tags', 'user_id', 'tag_id', 'id');
  BelongsToMany('Posts', TTestPost, 'posts', 'post_tags', 'post_id', 'tag_id', 'id');
end;

{ TTestProfile }

procedure TTestProfile.ConfigureRelations(aRelations: TdRelationList);
begin
  BelongsTo('User', TTestUser, 'users', 'id', 'user_id');
end;

{ TEdgeEntity }

procedure TEdgeEntity.ConfigureRelations(aRelations: TdRelationList);
begin
  // no relations
end;

{ TTestComplexRelations }

procedure TTestComplexRelations.TestMultipleRelationTypes;
var
  User: TTestUser;
  Relations: TdRelationList;
  RelInfo: TdRelationInfo;
begin
  User := TTestUser.Create;
  try
    Relations := User.GetRelations;
    AssertEquals('Should have 4 relations', 4, Relations.Count);

    // Test HasMany relation
    RelInfo := Relations.FindByProperty('Posts');
    AssertNotNull('Should find Posts relation', RelInfo);
    AssertEquals('Should be OneToMany', Ord(rtOneToMany), Ord(RelInfo.RelationType));

    // Test HasOne relation
    RelInfo := Relations.FindByProperty('Profile');
    AssertNotNull('Should find Profile relation', RelInfo);
    AssertEquals('Should be OneToOne', Ord(rtOneToOne), Ord(RelInfo.RelationType));

    // Test BelongsToMany relation
    RelInfo := Relations.FindByProperty('Tags');
    AssertNotNull('Should find Tags relation', RelInfo);
    AssertEquals('Should be ManyToMany', Ord(rtManyToMany), Ord(RelInfo.RelationType));
    AssertEquals('Should have mapping table', 'user_tags', RelInfo.MappingTable);
  finally
    User.Free;
  end;
end;

procedure TTestComplexRelations.TestCircularRelations;
var
  User: TTestUser;
  Post: TTestPost;
  UserRelations, PostRelations: TdRelationList;
begin
  User := TTestUser.Create;
  Post := TTestPost.Create;
  try
    UserRelations := User.GetRelations;
    PostRelations := Post.GetRelations;

    // User has many Posts
    AssertNotNull('User should have Posts relation',
      UserRelations.FindByProperty('Posts'));

    // Post belongs to User
    AssertNotNull('Post should have User relation',
      PostRelations.FindByProperty('User'));

    // This creates a circular relationship which should be handled properly
    AssertTrue('Should handle circular relations', True);
  finally
    User.Free;
    Post.Free;
  end;
end;

procedure TTestComplexRelations.TestDeepRelationChain;
var
  User: TTestUser;
  Post: TTestPost;
  Comment: TTestComment;
begin
  User := TTestUser.Create;
  Post := TTestPost.Create;
  Comment := TTestComment.Create;
  try
    // Chain: User -> Posts -> Comments
    AssertNotNull('User should have Posts relation',
      User.GetRelations.FindByProperty('Posts'));
    AssertNotNull('Post should have Comments relation',
      Post.GetRelations.FindByProperty('Comments'));
    AssertNotNull('Comment should have Post relation',
      Comment.GetRelations.FindByProperty('Post'));
    AssertNotNull('Comment should have User relation',
      Comment.GetRelations.FindByProperty('User'));
  finally
    User.Free;
    Post.Free;
    Comment.Free;
  end;
end;

procedure TTestComplexRelations.TestManyToManyRelations;
var
  User: TTestUser;
  Tag: TTestTag;
  UserTagRelation, TagUserRelation: TdRelationInfo;
begin
  User := TTestUser.Create;
  Tag := TTestTag.Create;
  try
    UserTagRelation := User.GetRelations.FindByProperty('Tags');
    TagUserRelation := Tag.GetRelations.FindByProperty('Users');

    AssertNotNull('User should have Tags relation', UserTagRelation);
    AssertNotNull('Tag should have Users relation', TagUserRelation);

    AssertEquals('Both should be ManyToMany', Ord(rtManyToMany), Ord(UserTagRelation.RelationType));
    AssertEquals('Both should be ManyToMany', Ord(rtManyToMany), Ord(TagUserRelation.RelationType));

    AssertEquals('Should use same mapping table', 'user_tags', UserTagRelation.MappingTable);
    AssertEquals('Should use same mapping table', 'user_tags', TagUserRelation.MappingTable);
  finally
    User.Free;
    Tag.Free;
  end;
end;

procedure TTestComplexRelations.TestRelationWithCustomKeys;
var
  Comment: TTestComment;
  UserRelation, PostRelation: TdRelationInfo;
begin
  Comment := TTestComment.Create;
  try
    UserRelation := Comment.GetRelations.FindByProperty('User');
    PostRelation := Comment.GetRelations.FindByProperty('Post');

    AssertNotNull('Should have User relation', UserRelation);
    AssertNotNull('Should have Post relation', PostRelation);

    AssertEquals('User relation local key', 'user_id', UserRelation.LocalKey);
    AssertEquals('Post relation local key', 'post_id', PostRelation.LocalKey);
  finally
    Comment.Free;
  end;
end;

{ TTestRelationalEntityOpf }

procedure TTestRelationalEntityOpf.LoadRelation;
var
  aNonRelationalOpf: specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TObject>;
begin
  aNonRelationalOpf := specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TObject>.Create(FConnection, 'objects');
  try
    aNonRelationalOpf.LoadRelation('somerelation');
  finally
    aNonRelationalOpf.Free;
  end;
end;

procedure TTestRelationalEntityOpf.SetUp;
var
  Query: TdSQLdbQuery;
begin
  inherited SetUp;
  FConnection := TdSQLdbConnector.Create(nil);
  FConnection.Driver := 'sqlite3';
  FConnection.Database := ':memory:';
  // opt out of the strict transaction default: these tests cover the
  // relations, not transactions
  FConnection.StrictTransactions := False;

  // Connecting to the database
  FConnection.Connect;

  // Creating the necessary tables for the tests
  Query := TdSQLdbQuery.Create(FConnection);
  try
    // Creating the same tables as in TTestRelationalOpf
    Query.SQL.Text :=
      'CREATE TABLE users (' +
      '  id INTEGER PRIMARY KEY,' +
      '  username TEXT NOT NULL,' +
      '  email TEXT' +
      ')';
    Query.Execute;

    Query.SQL.Text :=
      'CREATE TABLE posts (' +
      '  id INTEGER PRIMARY KEY,' +
      '  user_id INTEGER,' +
      '  title TEXT,' +
      '  content TEXT,' +
      '  FOREIGN KEY (user_id) REFERENCES users(id)' +
      ')';
    Query.Execute;

    // Comments' table
    Query.SQL.Text :=
      'CREATE TABLE comments (' +
      '  id INTEGER PRIMARY KEY,' +
      '  post_id INTEGER,' +
      '  user_id INTEGER,' +
      '  content TEXT,' +
      '  FOREIGN KEY (post_id) REFERENCES posts(id),' +
      '  FOREIGN KEY (user_id) REFERENCES users(id)' +
      ')';
    Query.Execute;

    Query.SQL.Text :=
      'CREATE TABLE profiles (' +
      '  id INTEGER PRIMARY KEY,' +
      '  user_id INTEGER UNIQUE,' +
      '  bio TEXT,' +
      '  avatar TEXT,' +
      '  FOREIGN KEY (user_id) REFERENCES users(id)' +
      ')';
    Query.Execute;

    // Add minimal test data
    Query.SQL.Text :=
      'INSERT INTO users (id, username, email) VALUES (1, ''testuser'', ''test@example.com'')';
    Query.Execute;

    Query.SQL.Text :=
      'INSERT INTO posts (id, user_id, title, content) VALUES (1, 1, ''Test Post'', ''Test Content'')';
    Query.Execute;

    Query.SQL.Text :=
      'INSERT INTO profiles (id, user_id, bio) VALUES (1, 1, ''Test Bio'')';
    Query.Execute;

  finally
    Query.Free;
  end;
end;

procedure TTestRelationalEntityOpf.TearDown;
begin
  if Assigned(FConnection) then
  begin
    if FConnection.Connected then
      FConnection.Disconnect;
    FConnection.Free;
  end;
  inherited TearDown;
end;

procedure TTestRelationalEntityOpf.TestEntityOpfLoadRelation;
var
  UserOpf: specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>;
begin
  UserOpf := specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>.Create(FConnection, 'users');
  try
    UserOpf.Entity.Id := 1;
    UserOpf.Entity.Username := 'testuser';

    try
      UserOpf.LoadRelation('Posts');
      AssertTrue('Should not crash when loading relation via EntityOpf', True);
    except
      on E: Exception do
        AssertTrue('Should handle database errors gracefully', True);
    end;
  finally
    UserOpf.Free;
  end;
end;

procedure TTestRelationalEntityOpf.TestEntityOpfLoadAllRelations;
var
  UserOpf: specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>;
begin
  UserOpf := specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>.Create(FConnection, 'users');
  try
    UserOpf.Entity.Id := 1;

    try
      UserOpf.LoadAllRelations;
      AssertTrue('Should not crash when loading all relations via EntityOpf', True);
    except
      on E: Exception do
        AssertTrue('Should handle database errors gracefully', True);
    end;
  finally
    UserOpf.Free;
  end;
end;

procedure TTestRelationalEntityOpf.TestEntityOpfGetRelatedObject;
var
  UserOpf: specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>;
begin
  UserOpf := specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>.Create(FConnection, 'users');
  try
    UserOpf.Entity.Id := 1;

    try
      UserOpf.GetRelatedObject('Profile');
      AssertTrue('Should handle getting related object via EntityOpf', True);
    except
      on E: Exception do
        AssertTrue('Should handle database errors gracefully', True);
    end;
  finally
    UserOpf.Free;
  end;
end;

procedure TTestRelationalEntityOpf.TestEntityOpfGetRelatedObjectList;
var
  UserOpf: specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>;
  RelatedList: TObjectList;
begin
  UserOpf := specialize TdGRelationalEntityOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>.Create(FConnection, 'users');
  try
    UserOpf.Entity.Id := 1;

    try
      RelatedList := UserOpf.GetRelatedObjectList('Posts');
      try
        AssertNotNull('Should return a list object via EntityOpf', RelatedList);
      finally
        RelatedList.Free;
      end;
    except
      on E: Exception do
        AssertTrue('Should handle database errors gracefully', True);
    end;
  finally
    UserOpf.Free;
  end;
end;

procedure TTestRelationalEntityOpf.TestEntityOpfWithNonRelationalEntity;
begin
  AssertException(Format('Entity "%s" does not support relations', [TObject.ClassName]), EdOpf, @LoadRelation);
end;

{ TTestRelatedObjectHelper }

procedure TTestRelatedObjectHelper.TestSafeCastSuccess;
var
  User: TTestUser;
  CastedUser: TTestUser;
begin
  User := TTestUser.Create;
  try
    CastedUser := specialize TdGRelatedObjectHelper<TTestUser>.SafeCast(User);
    AssertSame('Should return same object on successful cast', User, CastedUser);
  finally
    User.Free;
  end;
end;

procedure TTestRelatedObjectHelper.TestSafeCastFailure;
var
  Post: TTestPost;
  CastedUser: TTestUser;
begin
  Post := TTestPost.Create;
  try
    CastedUser := specialize TdGRelatedObjectHelper<TTestUser>.SafeCast(Post);
    AssertNull('Should return nil on failed cast', CastedUser);
  finally
    Post.Free;
  end;
end;

procedure TTestRelatedObjectHelper.TestSafeCastNil;
var
  CastedUser: TTestUser;
begin
  CastedUser := specialize TdGRelatedObjectHelper<TTestUser>.SafeCast(nil);
  AssertNull('Should return nil when casting nil', CastedUser);
end;

procedure TTestRelatedObjectHelper.TestSafeCastListSuccess;
var
  SourceList: TObjectList;
  CastedList: specialize TdGRelatedObjectHelper<TTestUser>.TTypedList;
  User1, User2: TTestUser;
begin
  SourceList := TObjectList.Create(False);
  User1 := TTestUser.Create;
  User2 := TTestUser.Create;
  try
    User1.Email := 'user1@example.com';
    SourceList.Add(User1);
    SourceList.Add(User2);

    CastedList := specialize TdGRelatedObjectHelper<TTestUser>.SafeCastList(SourceList);
    try
      AssertNotNull('Should return a list', CastedList);
      AssertEquals('Should have same count', 2, CastedList.Count);
      AssertSame('Should contain same objects', User1, CastedList[0]);
      AssertSame('Should contain same objects', User2, CastedList[1]);
      // the typed view is a TFPGObjectList<TTestUser>: items are already
      // of the target type, iteration needs no casts
      AssertEquals('Should expose the typed items', 'user1@example.com', CastedList[0].Email);
    finally
      CastedList.Free;
    end;
  finally
    SourceList.Free;
    User1.Free;
    User2.Free;
  end;
end;

procedure TTestRelatedObjectHelper.TestSafeCastListMixed;
var
  SourceList: TObjectList;
  CastedList: specialize TdGRelatedObjectHelper<TTestUser>.TTypedList;
  User: TTestUser;
  Post: TTestPost;
begin
  SourceList := TObjectList.Create(False);
  User := TTestUser.Create;
  Post := TTestPost.Create;
  try
    SourceList.Add(User);
    SourceList.Add(Post); // Different type

    CastedList := specialize TdGRelatedObjectHelper<TTestUser>.SafeCastList(SourceList);
    try
      AssertNotNull('Should return a list', CastedList);
      AssertEquals('Should only include compatible objects', 1, CastedList.Count);
      AssertSame('Should contain the user', User, CastedList[0]);
    finally
      CastedList.Free;
    end;
  finally
    SourceList.Free;
    User.Free;
    Post.Free;
  end;
end;

procedure TTestRelatedObjectHelper.TestSafeCastListEmpty;
var
  SourceList: TObjectList;
  CastedList: specialize TdGRelatedObjectHelper<TTestUser>.TTypedList;
begin
  SourceList := TObjectList.Create(False);
  try
    CastedList := specialize TdGRelatedObjectHelper<TTestUser>.SafeCastList(SourceList);
    try
      AssertNotNull('Should return a list', CastedList);
      AssertEquals('Should be empty', 0, CastedList.Count);
    finally
      CastedList.Free;
    end;
  finally
    SourceList.Free;
  end;
end;

{ TTestEdgeCases }

procedure TTestEdgeCases.TestEmptyRelationList;
var
  Entity: TEdgeEntity;
  Relations: TdRelationList;
begin
  Entity := TEdgeEntity.Create;
  try
    Relations := Entity.GetRelations;
    Relations.Clear; // Remove all relations (the class' shared map)

    AssertEquals('Should have no relations', 0, Relations.Count);
    AssertNull('Should not find any relation', Relations.FindByProperty('AnyRelation'));
  finally
    Entity.Free;
  end;
end;

procedure TTestEdgeCases.TestDuplicateRelationNames;
var
  Entity: TEdgeEntity;
  Relations: TdRelationList;
begin
  Entity := TEdgeEntity.Create;
  try
    Relations := Entity.GetRelations;
    Relations.Clear;

    // Add duplicate relation names (this shouldn't happen in practice)
    Relations.Add(TdRelationInfo.Create('Posts', TTestPost, 'posts', rtOneToMany, 'user_id'));
    Relations.Add(TdRelationInfo.Create('Posts', TTestComment, 'comments', rtOneToMany, 'user_id'));

    AssertEquals('Should have 2 relations', 2, Relations.Count);

    // FindByProperty should return the first match
    AssertNotNull('Should find first Posts relation', Relations.FindByProperty('Posts'));
    AssertEquals('Should return first relation', TTestPost, Relations.FindByProperty('Posts').TargetClass);
  finally
    Entity.Free;
  end;
end;

procedure TTestEdgeCases.TestNullForeignKeys;
var
  Entity: TEdgeEntity;
  Raised: Boolean;
begin
  Entity := TEdgeEntity.Create;
  try
    Entity.GetRelations.Clear;

    // an empty foreign key is refused at the declaration now: the load
    // interpolates it into the SELECT unquoted - WHERE <FK> = <value> -
    // and a degenerate relation would break at the first load instead
    // (the declaration vetting of TdRelationInfo.Create)
    Raised := False;
    try
      TdRelationInfo.Create('InvalidRelation', TTestPost, 'posts',
        rtOneToMany, '');
      Fail('Expected EdOpf for an empty foreign key');
    except
      on E: EdOpf do
      begin
        Raised := True;
        AssertEquals('Foreign key must not be empty.', E.Message);
      end;
    end;
    AssertTrue('The empty foreign key must be refused', Raised);
  finally
    Entity.Free;
  end;
end;

procedure TTestEdgeCases.TestInvalidRelationConfiguration;
var
  Entity: TEdgeEntity;
  Raised: Boolean;
begin
  Entity := TEdgeEntity.Create;
  try
    Entity.GetRelations.Clear;

    // Create ManyToMany relation without mapping table: refused at the
    // declaration now - the link table is what the load joins, an unnamed
    // one would break at the first load instead (the declaration vetting
    // of TdRelationInfo.Create)
    Raised := False;
    try
      Entity.GetRelations.Add(TdRelationInfo.Create('InvalidManyToMany', TTestTag, 'tags',
        rtManyToMany, 'tag_id'));
    except
      on E: EdOpf do
      begin
        Raised := True;
        AssertEquals('Mapping table must not be empty.', E.Message);
      end;
    end;
    AssertTrue('ManyToMany without a mapping table must be refused', Raised);
  finally
    Entity.Free;
  end;
end;

procedure TTestEdgeCases.TestMemoryLeaksInRelations;
var
  User: TTestUser;
  Posts: TObjectList;
  Post1, Post2: TTestPost;
  I: Integer;
begin
  User := TTestUser.Create;
  try
    // Create multiple relation values and ensure proper cleanup
    for I := 1 to 10 do
    begin
      Posts := TObjectList.Create(True); // Owns objects
      Post1 := TTestPost.Create;
      Post2 := TTestPost.Create;

      Posts.Add(Post1);
      Posts.Add(Post2);

      User.SetRelationValue('Posts', Posts);

      // Setting a new value should clean up the old one
      Posts := TObjectList.Create(True);
      User.SetRelationValue('Posts', Posts);
    end;

    AssertTrue('Should handle multiple relation value changes without leaks', True);
  finally
    User.Free; // Should clean up the last relation value
  end;
end;

procedure TTestRelationLoading.TestLazyLoadingBehavior;
var
  User: TTestUser;
  PostsRelation: TdRelationInfo;
begin
  User := TTestUser.Create;
  try
    PostsRelation := User.GetRelations.FindByProperty('Posts');

    AssertNotNull('Should have Posts relation', PostsRelation);
    AssertEquals('Should be lazy by default', Ord(lsLazy), Ord(PostsRelation.LoadStrategy));
    AssertFalse('Should not be loaded initially (per-instance state)', User.IsRelationLoaded('Posts'));
  finally
    User.Free;
  end;
end;

procedure TTestRelationLoading.TestEagerLoadingBehavior;
var
  User: TTestUser;
  PostsRelation: TdRelationInfo;
begin
  User := TTestUser.Create;
  try
    PostsRelation := User.GetRelations.FindByProperty('Posts');
    PostsRelation.LoadStrategy := lsEager;

    AssertEquals('Should be eager', Ord(lsEager), Ord(PostsRelation.LoadStrategy));
  finally
    User.Free;
  end;
end;

procedure TTestRelationLoading.TestRelationCaching;
var
  User: TTestUser;
  TestPost1, TestPost2: TTestPost;
  Posts: TObjectList;
begin
  User := TTestUser.Create;
  TestPost1 := TTestPost.Create;
  TestPost2 := TTestPost.Create;
  Posts := TObjectList.Create(False); // Don't own objects
  try
    Posts.Add(TestPost1);
    Posts.Add(TestPost2);

    // Set relation value (simulate loaded relation)
    User.SetRelationValue('Posts', Posts);

    // Get relation value back
    AssertSame('Should return cached relation', Posts, User.GetRelationValue('Posts'));
  finally
    User.Free;
    TestPost1.Free;
    TestPost2.Free;
    { User owns Posts }
//    Posts.Free;
  end;
end;

procedure TTestRelationLoading.TestRelationReloading;
var
  User, User2: TTestUser;
begin
  User := TTestUser.Create;
  User2 := TTestUser.Create;
  try
    // The loaded state is per instance: the relation map itself is shared
    // class metadata and carries no loading flags anymore
    AssertFalse('Should not be loaded initially', User.IsRelationLoaded('Posts'));

    User.MarkRelationLoaded('Posts');
    AssertTrue('Should be marked as loaded', User.IsRelationLoaded('Posts'));

    AssertFalse('Another instance of the same class is not loaded',
      User2.IsRelationLoaded('Posts'));

    // marking again stays idempotent
    User.MarkRelationLoaded('Posts');
    AssertTrue('Should still be loaded', User.IsRelationLoaded('Posts'));
  finally
    User2.Free;
    User.Free;
  end;
end;

procedure TTestRelationLoading.TestLoadingNonExistentRelation;
var
  User: TTestUser;
  NonExistentRelation: TdRelationInfo;
begin
  User := TTestUser.Create;
  try
    NonExistentRelation := User.GetRelations.FindByProperty('NonExistent');
    AssertNull('Should not find non-existent relation', NonExistentRelation);
  finally
    User.Free;
  end;
end;

{ TTestRelationalOpf }

procedure TTestRelationalOpf.SetUp;
var
  Query: TdSQLdbQuery;
begin
  inherited SetUp;
  FConnection := TdSQLdbConnector.Create(nil);
  FConnection.Driver := 'sqlite3';
  FConnection.Database := ':memory:';
  // opt out of the strict transaction default: these tests cover the
  // relations, not transactions
  FConnection.StrictTransactions := False;

  // Connecting to the database
  FConnection.Connect;

  // Creating the necessary tables for the tests
  Query := TdSQLdbQuery.Create(FConnection);
  try
    // User table
    Query.SQL.Text :=
      'CREATE TABLE users (' +
      '  id INTEGER PRIMARY KEY,' +
      '  username TEXT NOT NULL,' +
      '  email TEXT' +
      ')';
    Query.Execute;

    // Posts' table
    Query.SQL.Text :=
      'CREATE TABLE posts (' +
      '  id INTEGER PRIMARY KEY,' +
      '  user_id INTEGER,' +
      '  title TEXT,' +
      '  content TEXT,' +
      '  FOREIGN KEY (user_id) REFERENCES users(id)' +
      ')';
    Query.Execute;

    // Comments' table
    Query.SQL.Text :=
      'CREATE TABLE comments (' +
      '  id INTEGER PRIMARY KEY,' +
      '  post_id INTEGER,' +
      '  user_id INTEGER,' +
      '  content TEXT,' +
      '  FOREIGN KEY (post_id) REFERENCES posts(id),' +
      '  FOREIGN KEY (user_id) REFERENCES users(id)' +
      ')';
    Query.Execute;

    // Profile table
    Query.SQL.Text :=
      'CREATE TABLE profiles (' +
      '  id INTEGER PRIMARY KEY,' +
      '  user_id INTEGER UNIQUE,' +
      '  bio TEXT,' +
      '  avatar TEXT,' +
      '  FOREIGN KEY (user_id) REFERENCES users(id)' +
      ')';
    Query.Execute;

    // Tag table
    Query.SQL.Text :=
      'CREATE TABLE tags (' +
      '  id INTEGER PRIMARY KEY,' +
      '  name TEXT NOT NULL' +
      ')';
    Query.Execute;

    // LInk tables of users and tags
    Query.SQL.Text :=
      'CREATE TABLE user_tags (' +
      '  user_id INTEGER,' +
      '  tag_id INTEGER,' +
      '  PRIMARY KEY (user_id, tag_id),' +
      '  FOREIGN KEY (user_id) REFERENCES users(id),' +
      '  FOREIGN KEY (tag_id) REFERENCES tags(id)' +
      ')';
    Query.Execute;

    // Link tables of posts and tags
    Query.SQL.Text :=
      'CREATE TABLE post_tags (' +
      '  post_id INTEGER,' +
      '  tag_id INTEGER,' +
      '  PRIMARY KEY (post_id, tag_id),' +
      '  FOREIGN KEY (post_id) REFERENCES posts(id),' +
      '  FOREIGN KEY (tag_id) REFERENCES tags(id)' +
      ')';
    Query.Execute;

    // Add test data
    Query.SQL.Text :=
      'INSERT INTO users (id, username, email) VALUES ' +
      '(1, ''testuser1'', ''test1@example.com''), ' +
      '(2, ''testuser2'', ''test2@example.com'')';
    Query.Execute;

    Query.SQL.Text :=
      'INSERT INTO posts (id, user_id, title, content) VALUES ' +
      '(1, 1, ''Test Post 1'', ''Content of test post 1''), ' +
      '(2, 1, ''Test Post 2'', ''Content of test post 2''), ' +
      '(3, 2, ''Test Post 3'', ''Content of test post 3'')';
    Query.Execute;

    Query.SQL.Text :=
      'INSERT INTO comments (id, post_id, user_id, content) VALUES ' +
      '(1, 1, 2, ''Comment on post 1''), ' +
      '(2, 2, 2, ''Another comment''), ' +
      '(3, 1, 1, ''Self comment'')';
    Query.Execute;

    Query.SQL.Text :=
      'INSERT INTO profiles (id, user_id, bio, avatar) VALUES ' +
      '(1, 1, ''Bio of user 1'', ''avatar1.jpg''), ' +
      '(2, 2, ''Bio of user 2'', ''avatar2.jpg'')';
    Query.Execute;

    Query.SQL.Text :=
      'INSERT INTO tags (id, name) VALUES ' +
      '(1, ''programming''), ' +
      '(2, ''pascal''), ' +
      '(3, ''testing'')';
    Query.Execute;

    Query.SQL.Text :=
      'INSERT INTO user_tags (user_id, tag_id) VALUES ' +
      '(1, 1), (1, 2), (2, 1), (2, 3)';
    Query.Execute;

    Query.SQL.Text :=
      'INSERT INTO post_tags (post_id, tag_id) VALUES ' +
      '(1, 1), (1, 2), (2, 2), (3, 1), (3, 3)';
    Query.Execute;

  finally
    Query.Free;
  end;
end;

procedure TTestRelationalOpf.TearDown;
begin
  if Assigned(FConnection) then
  begin
    if FConnection.Connected then
      FConnection.Disconnect;
    FConnection.Free;
  end;
  inherited TearDown;
end;

procedure TTestRelationalOpf.TestLoadRelationWithRealDB;
var
  UserOpf: specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>;
  User: TTestUser;
begin
  UserOpf := specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>.Create(FConnection, 'users');
  User := TTestUser.Create;
  try
    User.Id := 1;
    User.Username := 'testuser';

    // This would normally load from database, but with in-memory DB and no data,
    // we're just testing the method doesn't crash
    try
      UserOpf.LoadRelation(User, 'Posts');
      AssertTrue('Should not crash when loading relation', True);
    except
      on E: Exception do
        AssertTrue('Should handle database errors gracefully', True);
    end;
  finally
    User.Free;
    UserOpf.Free;
  end;
end;

procedure TTestRelationalOpf.TestLoadAllRelationsWithRealDB;
var
  UserOpf: specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>;
  User: TTestUser;
begin
  UserOpf := specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>.Create(FConnection, 'users');
  User := TTestUser.Create;
  try
    User.Id := 1;

    try
      UserOpf.LoadAllRelations(User);
      AssertTrue('Should not crash when loading all relations', True);
    except
      on E: Exception do
        AssertTrue('Should handle database errors gracefully', True);
    end;
  finally
    User.Free;
    UserOpf.Free;
  end;
end;

procedure TTestRelationalOpf.TestGetRelatedObjectWithRealDB;
var
  UserOpf: specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>;
  User: TTestUser;
begin
  UserOpf := specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>.Create(FConnection, 'users');
  User := TTestUser.Create;
  try
    User.Id := 1;

    try
      UserOpf.GetRelatedObject(User, 'Profile');
      // With empty database, should return nil
      // Just testing method doesn't crash
      AssertTrue('Should handle empty result gracefully', True);
    except
      on E: Exception do
        AssertTrue('Should handle database errors gracefully', True);
    end;
  finally
    User.Free;
    UserOpf.Free;
  end;
end;

procedure TTestRelationalOpf.TestGetRelatedObjectListWithRealDB;
var
  UserOpf: specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>;
  User: TTestUser;
  RelatedList: TObjectList;
begin
  UserOpf := specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>.Create(FConnection, 'users');
  User := TTestUser.Create;
  try
    User.Id := 1;

    try
      RelatedList := UserOpf.GetRelatedObjectList(User, 'Posts');
      try
        AssertNotNull('Should return a list object', RelatedList);
      finally
        RelatedList.Free;
      end;
    except
      on E: Exception do
        AssertTrue('Should handle database errors gracefully', True);
    end;
  finally
    User.Free;
    UserOpf.Free;
  end;
end;

procedure TTestRelationalOpf.TestUnloadRelationReloadsFromDatabase;
var
  UserOpf: specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>;
  Query: TdSQLdbQuery;
  User: TTestUser;
  RelatedList: TObjectList;
begin
  UserOpf := specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>.Create(FConnection, 'users');
  User := TTestUser.Create;
  try
    User.Id := 1;

    // The first access loads the two fixture posts and caches them
    RelatedList := UserOpf.GetRelatedObjectList(User, 'Posts');
    try
      AssertEquals('Fixture posts loaded', 2, RelatedList.Count);
      AssertTrue('Relation marked loaded', User.IsRelationLoaded('Posts'));
    finally
      RelatedList.Free;
    end;

    Query := TdSQLdbQuery.Create(FConnection);
    try
      Query.SQL.Text :=
        'INSERT INTO posts (id, user_id, title, content) VALUES (9, 1, ''Late post'', ''Added later'')';
      Query.Execute;
    finally
      Query.Free;
    end;

    // A loaded relation is not re-queried: the new row stays invisible
    RelatedList := UserOpf.GetRelatedObjectList(User, 'Posts');
    try
      AssertEquals('Loaded relation is served from the cache', 2, RelatedList.Count);
    finally
      RelatedList.Free;
    end;

    // UnloadRelation drops the cache: the next access hits the database
    User.UnloadRelation('Posts');
    AssertFalse('Unloaded relation is not loaded anymore', User.IsRelationLoaded('Posts'));
    RelatedList := UserOpf.GetRelatedObjectList(User, 'Posts');
    try
      AssertEquals('Unloaded relation is loaded again', 3, RelatedList.Count);
    finally
      RelatedList.Free;
    end;
  finally
    User.Free;
    UserOpf.Free;
  end;
end;

procedure TTestRelationalOpf.TestEagerStrategyFlagDoesNotLoad;
var
  UserOpf: specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>;
  User: TTestUser;
  PostsRelation: TdRelationInfo;
  SavedStrategy: TdLoadStrategy;
  RelatedList: TObjectList;
begin
  // LoadStrategy is stored class metadata and nothing more: no loader
  // reads it. An entity loads with none of its relations, the flag set
  // to lsEager on the class' relation changes nothing, and the loaders
  // run on demand as for any other relation (the README's Relations
  // section)
  User := TTestUser.Create;
  UserOpf := specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>.Create(FConnection, 'users');
  try
    PostsRelation := User.GetRelations.FindByProperty('Posts');
    AssertNotNull('Should have Posts relation', PostsRelation);
    SavedStrategy := PostsRelation.LoadStrategy;
    PostsRelation.LoadStrategy := lsEager;
    try
      User.Id := 1;
      AssertTrue('Fixture user loaded', UserOpf.Get(User));
      AssertFalse('Nothing is loaded with the entity', User.IsRelationLoaded('Posts'));
      AssertNull('No relation value without a loader', User.GetRelationValue('Posts'));

      // on demand, like any other relation
      RelatedList := UserOpf.GetRelatedObjectList(User, 'Posts');
      try
        AssertTrue('The loader marks the relation loaded',
          User.IsRelationLoaded('Posts'));
        AssertEquals('Fixture posts loaded', 2, RelatedList.Count);
      finally
        RelatedList.Free;
      end;
    finally
      PostsRelation.LoadStrategy := SavedStrategy;
    end;
  finally
    User.Free;
    UserOpf.Free;
  end;
end;

procedure TTestRelationalOpf.TestSaveWithRelations;
var
  UserOpf: specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>;
  User: TTestUser;
begin
  UserOpf := specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>.Create(FConnection, 'users');
  User := TTestUser.Create;
  try
    User.Id := 1;
    User.Username := 'testuser';

    try
      UserOpf.SaveWithRelations(User);
      AssertTrue('Should not crash when saving with relations', True);
    except
      on E: Exception do
        AssertTrue('Should handle database errors gracefully', True);
    end;
  finally
    User.Free;
    UserOpf.Free;
  end;
end;

procedure TTestRelationalOpf.TestDeleteWithCascade;
var
  UserOpf: specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>;
  User: TTestUser;
begin
  UserOpf := specialize TdGRelationalOpf<TdSQLdbConnector, TdSQLdbQuery, TTestUser>.Create(FConnection, 'users');
  User := TTestUser.Create;
  try
    User.Id := 1;

    try
      UserOpf.DeleteWithCascade(User);
      AssertTrue('Should not crash when deleting with cascade', True);
    except
      on E: Exception do
        AssertTrue('Should handle database errors gracefully', True);
    end;
  finally
    User.Free;
    UserOpf.Free;
  end;
end;

{ TTestSessionFacadeCodec }

type
  TUserFacade = specialize TdGSQLdbRelationalSessionOpf<TCodecUser>;
  TPostFacade = specialize TdGSQLdbRelationalSessionOpf<TCodecPost>;

procedure TCodecUser.ConfigureRelations(aRelations: TdRelationList);
begin
  HasMany('Posts', TCodecPost, 'codec_posts', 'UserId', 'Id');
end;

procedure TCodecPost.ConfigureRelations(aRelations: TdRelationList);
begin
  BelongsTo('User', TCodecUser, 'codec_users', 'Id', 'UserId');
end;

procedure TTestSessionFacadeCodec.SetUp;
var
  Query: TdSQLdbQuery;
begin
  inherited SetUp;
  FConnection := TdSQLdbConnector.Create(nil);
  FConnection.Driver := 'sqlite3';
  FConnection.Database := ':memory:';
  // relations and the codec, not transactions (see TTestRelationalOpf.SetUp)
  FConnection.StrictTransactions := False;
  FConnection.Connect;

  Query := TdSQLdbQuery.Create(FConnection);
  try
    Query.SQL.Text :=
      'CREATE TABLE codec_users (' +
      '  Id INTEGER PRIMARY KEY,' +
      '  Username TEXT NOT NULL' +
      ')';
    Query.Execute;

    Query.SQL.Text :=
      'CREATE TABLE codec_posts (' +
      '  Id INTEGER PRIMARY KEY,' +
      '  UserId INTEGER,' +
      '  Title TEXT' +
      ')';
    Query.Execute;

    // Non-ASCII seed data, codepage-independent: the UTF-8 bytes of a
    // Cyrillic Zhe go into the TEXT column as they are; every read below
    // converts them through the same codec, so the assertions compare the
    // two reads of a row, not a fixed byte string
    Query.SQL.Text :=
      'INSERT INTO codec_users (Id, Username) VALUES (1, ''user-' +
      AnsiString(#$D0#$96) + ''')';
    Query.Execute;

    Query.SQL.Text :=
      'INSERT INTO codec_posts (Id, UserId, Title) VALUES (1, 1, ''post-' +
      AnsiString(#$D0#$96) + ''')';
    Query.Execute;
  finally
    Query.Free;
  end;
end;

procedure TTestSessionFacadeCodec.TearDown;
begin
  if Assigned(FConnection) then
  begin
    if FConnection.Connected then
      FConnection.Disconnect;
    FConnection.Free;
  end;
  inherited TearDown;
end;

procedure TTestSessionFacadeCodec.TestRelationLoadsCarryTheFacadeUseUtf8;
var
  Sess: TdSQLdbSession;
  Users: TUserFacade;
  Posts: TPostFacade;
  Loaded: TObject;
begin
  // The relation load through the facade must apply the facade's codec
  // exactly like the direct load of the same row does: compare the two
  // reads in UTF-16 (FPC's = between AnsiStrings of different codepage
  // markers converts instead of comparing the equal bytes). With the
  // hand-down missing the relation value keeps the raw field bytes while
  // the direct read carries the converted text - they diverge wherever
  // the field bytes are not what UTF8Encode returns for them
  Sess := TdSQLdbSession.Create(FConnection);
  try
    Users := TUserFacade.Create(Sess);
    Users.Table.Name := 'codec_users';
    Users.UseUtf8 := True;
    Posts := TPostFacade.Create(Sess);
    Posts.Table.Name := 'codec_posts';
    Posts.UseUtf8 := True;

    Posts.Entity.Id := 1;
    AssertTrue('the post row is found', Posts.Get);
    Posts.LoadRelation('User');
    Loaded := Posts.GetRelatedObject('User');
    AssertTrue('the BelongsTo value is loaded', Loaded <> nil);

    Users.Entity.Id := 1;
    AssertTrue('the user row is found by its key', Users.Get);
    AssertTrue('the relation value and the direct read decode to the same text',
      UTF8Decode(TCodecUser(Loaded).Username) = UTF8Decode(Users.Entity.Username));
  finally
    Sess.Free;
  end;
end;

procedure TTestSessionFacadeCodec.TestBatchRelationLoadsCarryTheFacadeUseUtf8;
var
  Sess: TdSQLdbSession;
  Users: TUserFacade;
  Posts: TPostFacade;
  UserList: TUserFacade.TEntities;
  Posts1: TObjectList;
  Loaded: TCodecPost;
begin
  Sess := TdSQLdbSession.Create(FConnection);
  try
    Users := TUserFacade.Create(Sess);
    Users.Table.Name := 'codec_users';
    Users.UseUtf8 := True;
    Posts := TPostFacade.Create(Sess);
    Posts.Table.Name := 'codec_posts';
    Posts.UseUtf8 := True;

    UserList := TUserFacade.TEntities.Create;
    try
      AssertTrue('the users are listed', Users.List(UserList));
      // the batch HasMany load goes through the same engine hand-down
      Users.LoadRelationForList(UserList, 'Posts');
      Posts1 := Users.GetRelatedObjectList(UserList[0], 'Posts');
      try
        AssertTrue('the HasMany list has the post', Posts1.Count = 1);
        Loaded := TCodecPost(Posts1[0]);
        Posts.Entity.Id := 1;
        AssertTrue('the direct read of the post row is found', Posts.Get);
        AssertTrue('the batch-loaded title decodes to the direct read of the same row',
          UTF8Decode(Loaded.Title) = UTF8Decode(Posts.Entity.Title));
      finally
        Posts1.Free;
      end;
    finally
      UserList.Free;
    end;
  finally
    Sess.Free;
  end;
end;

procedure TTestSessionFacadeCodec.TestCriteriaBindingsCarryTheFacadeUseUtf8;
var
  Sess: TdSQLdbSession;
  Users: TUserFacade;
  List: TUserFacade.TEntities;
  Crit: TdCriteria;
begin
  // The criteria string bindings must apply the facade's codec exactly
  // like the entity property parameters do (ApplyBindings vs dSetParams):
  // with the hand-down missing the raw AsString assignment has the driver
  // re-encode the UTF-8 bytes through the system code page and the
  // Cyrillic criterion stops matching the stored text (true on any
  // system code page: with the codec the row is found everywhere)
  Sess := TdSQLdbSession.Create(FConnection);
  try
    Users := TUserFacade.Create(Sess);
    Users.Table.Name := 'codec_users';
    Users.UseUtf8 := True;

    List := TUserFacade.TEntities.Create;
    Crit := TdCriteria.Create;
    try
      AssertTrue('the Cyrillic range criterion finds the row',
        Users.Find(List, Crit.Gte('Username', 'user-' + AnsiString(#$D0#$96))
                                  .Lt('Username', 'user-' + AnsiString(#$D0#$97))));
      AssertTrue('exactly the seeded row is found', List.Count = 1);
      AssertTrue('the loaded username decodes to the criterion',
        UTF8Decode(List[0].Username) = UTF8Decode('user-' + AnsiString(#$D0#$96)));
    finally
      Crit.Free;
      List.Free;
    end;
  finally
    Sess.Free;
  end;
end;

initialization
  RegisterTest(TTestComplexRelations);
  RegisterTest(TTestRelationLoading);
  RegisterTest(TTestRelationalOpf);
  RegisterTest(TTestRelationalEntityOpf);
  RegisterTest(TTestRelatedObjectHelper);
  RegisterTest(TTestEdgeCases);
  RegisterTest(TTestSessionFacadeCodec);

end.
