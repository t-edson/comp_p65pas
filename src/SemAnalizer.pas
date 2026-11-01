{Unidad que implementa las estructuras de datos que se usan en el Análisis Semántico.}
unit SemAnalizer;
{$mode objfpc}{$H+}
interface
uses
  Classes, SysUtils, Math, AstPascal, LazLogger, alexiaLex;
type
  //Tipos de símbolos
  TSymbolKind = (
    skVariable,      //Variable
    skConstant,      //Constante
    skType,          //Tipo
    skProcedure,     //Procedimiento
    skFunction,      //Función
    skParameter,     //Parámetro
    skField,         //Campo
    skEnumValue      //Valor de enumerado
  );

  //Clase TScope
  TScope = class;

  //Símbolo (identificador declarado)
  TSymbol = class
  private
    FName: string;
    FKind: TSymbolKind;          //Tipo de símbolo.
    FTypeDef: TTypeDef;          //Definición del tipo del símbolo.
    FDeclaration: TASTNode;      //Referencia al nodo donde se declara el símbolo.
    FScope: TScope;              //Ámbito del símbolo
    FIsForward: Boolean;
    FIsIntrinsic: Boolean;
    FParameters: TASTNodeList;   //Lista de parámetros
    FReturnType: TTypeDef;       //Tipo de retorno, cuando es función.
    FOrdinalValue: Integer;      //Valor ordinal del enumerdo. Solo aplica a skEnumValue.
    FTypeDefOwner: Boolean;   //Indica si es propietario del objeto FDataType
    FIsReturnTypeOwner: Boolean; //Indica si es propietario del objeto FReturnType
    FIsSelf: Boolean;            //Indica que es la referencia a "Self".
  public
    property Name: string read FName;
    property Kind: TSymbolKind read FKind;
    property TypeDef: TTypeDef read FTypeDef write FTypeDef;
    property Declaration: TASTNode read FDeclaration write FDeclaration;
    property Scope: TScope read FScope write FScope;
    property IsForward: Boolean read FIsForward write FIsForward;
    property IsIntrinsic: Boolean read FIsIntrinsic write FIsIntrinsic;
    property Parameters: TASTNodeList read FParameters write FParameters;
    //Tipo de retorno. Usado solo para procedimientos y funciones.
    {Se mantiene separado de "DataType" porque son semánticamente diferentes.}
    property ReturnType: TTypeDef read FReturnType write FReturnType;
    //Valor ordinal de un tipo enumerado
    property OrdinalValue: Integer read FOrdinalValue write FOrdinalValue;
    //Banderas
    property TypeDefOwner: Boolean read FTypeDefOwner write FTypeDefOwner;
    property IsReturnTypeOwner: Boolean read FIsReturnTypeOwner write FIsReturnTypeOwner;
    property IsSelf: Boolean read FIsSelf write FIsSelf;
  public //Inicialización
    constructor Create(const AName: string; AKind: TSymbolKind);
    destructor Destroy; override;
  end;

  //Ámbito (scope)
  TScope = class
  private
    FParent: TScope;         //Ámbito padre
    FSymbols: TStringList;   //Lista de símbolos
    FChildScopes: TList;
  public
    procedure Declare(Sym: TSymbol);
    function Lookup(const AName: string): TSymbol;
    function LookupRecursive(const AName: string): TSymbol;
    function GetSymbols: TStringList;
    procedure AddChild(Child: TScope);
    property Parent: TScope read FParent;
  public  //Inicialización
    procedure Clear;
    constructor Create(AParent: TScope = nil);
    destructor Destroy; override;
  end;

  //Analizador semántico
  TSemanticAnalyzer = class
  private
    msg: TMessageManager;    //Referencia al gestor de mensajes
    lex: TAleLexer;
    FGlobalScope: TScope;    //Ámbito global
    FCurrentScope: TScope;   //Ámbito actual
    FCurrentProcedure: TProcFunctDecl;
    FErrors: Integer;
    FWarnings: Integer;
    FCurrentUnit: TUnit;
    FInWith: Boolean;
    FWithScope: TScope;
    procedure VisitTypeDecl(TypeDecl: TTypeDecl);
  private  //Referencias directas a los tipos predefinidos
    TYPE_BYTE,
    TYPE_WORD,
    TYPE_INTEG,
    TYPE_REAL,
    TYPE_BOOL,
    TYPE_CHAR,
    TYPE_STRING,
    TYPE_POINTR: TSimpleTypeDef;
    TYPE_SET: TSetTypeDef;
  private  //Referencias a funciones del sistema
    SYS_LENGTH,
    SYS_INTTOSTR,
    SYS_FLOATTOSTR,
    SYS_BOOLTOSTR,
    SYS_STRTOINT,
    SYS_STRTOFLOAT,
    SYS_STRTOBOOL,
    SYS_CHR,
    SYS_SQRT,
    SYS_ABS,
    SYS_SETLENGTH: TSymbol;
  public   //Atributos publicos
    property Errors: Integer read FErrors;
    property Warnings: Integer read FWarnings;
    property GlobalScope: TScope read FGlobalScope;
  private  //Utilidades y ámbitos
    //Utilidades
    function IsInFunction: Boolean;
    function IsInProcedure: Boolean;
    function GetCurrentFunction: TProcFunctDecl;
    function GetCurrentProcedure: TProcFunctDecl;
    procedure CheckForwardDeclarations;
    function CompareParameters(Sym: TSymbol; Proc: TProcFunctDecl): Boolean;
    //Mensajes
    procedure GenError(const txt: string; const SrcPos: TSrcPos);
    procedure Warning(const txt: string; const SrcPos: TSrcPos);
    // Manejo de ámbitos
    procedure EnterScope;
    procedure ExitScope;
    procedure EnterWithScope(RecordVar: TExpression);
    procedure ExitWithScope;
  private  //Resolución de tipos
    function GetOrdinalValue(Expr1: TExpression): Integer;
    function ResolveType(const TypeName: string): TTypeDef;
    function GetFinalTypeDef(TypeDef: TTypeDef): TTypeDef;
    function ResolveTypeDef(TypeDef: TTypeDef): TTypeDef;
    public
    function GetTypeOf(Expr: TExpression): TTypeDef;
    private
    function AreTypesCompatible(TypeDef1, TypeDef2: TTypeDef): Boolean;
    function GetLengthType(Argument: TExpression): TTypeDef;
  private  //Registro de símbolos
    procedure RegisterDeclarations(Decls: TASTNodeList);
    procedure RegisterProcDecl(ProcFunctDecl: TProcFunctDecl);
    procedure RegisterVarDecl(VarDecl: TVarDecl);
    procedure RegisterConstDecl(ConstDecl: TConstDecl);
    procedure RegisterTypeDecl(TypeDecl: TTypeDecl);
  private  //Visitantes de declaraciones y definiciones de tipos
    procedure VisitVarDecl(VarDecl: TVarDecl);
    procedure VisitConstDecl(ConstDecl: TConstDecl);
    procedure VisitProcFunctDecl(ProcFunctDecl: TProcFunctDecl);
    //Definiciones de tipos
    procedure VisitAliasTypeDef(AliasTypeDef: TAliasTypeDef);
    procedure VisitArrayTypeDef(ArrayType: TArrayTypeDef);
    procedure VisitRecordTypeDef(RecordType: TRecordTypeDef);
    procedure VisitEnumTypeDef(EnumType: TEnumTypeDef);
    procedure VisitSubrangeTypeDef(SubrangeType: TSubranTypeDef);
    procedure VisitPointerTypeDef(PointerType: TPointerTypeDef);
    procedure VisitSetTypeDef(SetType: TSetTypeDef);
  private  //Visitantes de expresiones
    procedure VisitNumberLiteral(NumLit: TNumberLiteral);
    procedure VisitBooleanLiteral(BoolLit: TBooleanLiteral);
    procedure VisitStringLiteral(StrLit: TStringLiteral);
    procedure VisitArrayLiteral(ArrayLit: TArrayLiteral);
    procedure VisitRecordLiteral(RecordLit: TRecordLiteral);
    procedure VisitPointerLiteral(PointerLit: TPointerLiteral);
    procedure VisitSetLiteral(SetLit: TSetLiteral);
    function VisitIdentifierRef(IdentRef: TIdentifierRef): TSymbol;
    procedure VisitBinaryOp(BinOp: TBinaryOp);
    procedure VisitUnaryOp(UnaryOp: TUnaryOp);
    procedure VisitProcFunctCall(ProcFuncCall: TProcFunctCall);
    procedure VisitFieldAccess(FieldAccess: TFieldAccess);
    procedure VisitPointerDeref(PointerDeref: TPointerDeref);
    procedure VisitArrayRef(ArrayRef: TArrayRef);
  private  //Visitantes de sentencias
    procedure VisitAssignment(Assign: TAssignment);
    procedure VisitIfStatement(IfStmt: TIfStatement);
    procedure VisitWhileLoop(WhileLoop: TWhileLoop);
    procedure VisitRepeatUntil(RepeatUntil: TRepeatUntil);
    procedure VisitForLoop(ForLoop: TForLoop);
    procedure VisitCaseStatement(CaseStmt: TCaseStatement);
    procedure VisitCaseBranch(CaseBranch: TCaseBranch);
    procedure VisitWithStatement(WithStmt: TWithStatement);
    procedure VisitExitStatement(ExitStmt: TExitStatement);
  private  //Visitantes de nodos principales
    procedure VisitNode(Node: TASTNode);
    procedure VisitBlock(Block: TBlock);
    procedure VisitProgram(Prog: TProgram);
    procedure VisitUnit(Unit0: TUnit);
  public   //Análisis e Inicialización
    function Analyze(Prog: TProgram): Boolean; overload;
    function Analyze(Unit0: TUnit): Boolean; overload;
    procedure Reset;
    procedure RegisterBuiltinTypes;
    procedure RegisterIntrinsicProcedures;
    constructor Create(Amsg: TMessageManager; Alex: TAleLexer);
    destructor Destroy; override;
  end;

implementation

{$region "TSymbol y TScope"}
{ TSymbol }
constructor TSymbol.Create(const AName: string; AKind: TSymbolKind);
begin
  FName := AName;
  FKind := AKind;
  FTypeDef := nil;
  FDeclaration := nil;
  FScope := nil;
  FIsForward := False;
  FParameters := nil;
  FReturnType := nil;
end;
destructor TSymbol.Destroy;
begin
  FParameters.Free;   //Libera por si se ha usado
  //Libera tipo de datos, si este analizador es el propietario
  if FTypeDefOwner then FTypeDef.Free;
  //Libera tipo de retorno, si este analizador es el propietario
  if FIsReturnTypeOwner then FReturnType.Free;
  inherited;
end;
{ TScope }
procedure TScope.Declare(Sym: TSymbol);
var
  i: Integer;
begin
  if FSymbols.Find(Sym.Name, i) then
    raise Exception.Create('Símbolo ya declarado: ' + Sym.Name);
  Sym.Scope := Self;
  FSymbols.AddObject(Sym.Name, Sym);
end;
function TScope.Lookup(const AName: string): TSymbol;
var
  i: Integer;
begin
  if FSymbols.Find(AName, i) then
    Result := TSymbol(FSymbols.Objects[i])
  else
    Result := nil;
end;
function TScope.LookupRecursive(const AName: string): TSymbol;
var
  Scope: TScope;
begin
  Scope := Self;
  while Scope <> nil do begin
    Result := Scope.Lookup(AName);
    if Result <> nil then
      Exit;
    Scope := Scope.FParent;
  end;
  Result := nil;
end;
function TScope.GetSymbols: TStringList;
begin
  Result := FSymbols;
end;
procedure TScope.AddChild(Child: TScope);
begin
  FChildScopes.Add(Child);
end;
procedure TScope.Clear;
var
  i: Integer;
begin
  //Liberar símbolos
  for i := 0 to FSymbols.Count - 1 do begin
    FSymbols.Objects[i].Destroy;
  end;
  FSymbols.Clear;
  //Liberar ámbitos hijos recursivamente
  for i := 0 to FChildScopes.Count - 1 do begin
    TScope(FChildScopes[i]).Destroy;
  end;
  FChildScopes.Clear;
end;
constructor TScope.Create(AParent: TScope = nil);
begin
  FParent := AParent;
  FSymbols := TStringList.Create;
  FSymbols.Sorted := True;
  FChildScopes := TList.Create;
end;
destructor TScope.Destroy;
var
  i: Integer;
begin
  for i := 0 to FChildScopes.Count - 1 do begin
    TScope(FChildScopes[i]).Free;
  end;
  FChildScopes.Destroy;
  for i := 0 to FSymbols.Count - 1 do begin
    FSymbols.Objects[i].Free;
  end;
  FSymbols.Destroy;
  inherited;
end;
{$endregion}
{ TSemanticAnalyzer }
{$region "Utilidades y ámbitos"}
// Utilidades
function TSemanticAnalyzer.IsInFunction: Boolean;
begin
  Result := (FCurrentProcedure <> nil) and FCurrentProcedure.IsFunction;
end;
function TSemanticAnalyzer.IsInProcedure: Boolean;
begin
  Result := (FCurrentProcedure <> nil) and not FCurrentProcedure.IsFunction;
end;
function TSemanticAnalyzer.GetCurrentFunction: TProcFunctDecl;
begin
  if IsInFunction then
    Result := FCurrentProcedure
  else
    Result := nil;
end;
function TSemanticAnalyzer.GetCurrentProcedure: TProcFunctDecl;
begin
  if IsInProcedure then
    Result := FCurrentProcedure
  else
    Result := nil;
end;
procedure TSemanticAnalyzer.CheckForwardDeclarations;
var
  i: Integer;
  Sym: TSymbol;
  Symbols: TStringList;
begin
  //Recorrer todos los símbolos del ámbito global
  Symbols := FGlobalScope.GetSymbols;
  for i := 0 to Symbols.Count - 1 do begin
    Sym := TSymbol(Symbols.Objects[i]);
    if Sym.IsForward then
      GenError('Declaración FORWARD sin implementación: ' + Sym.Name,
            Sym.Declaration.SrcPos);
  end;
end;
function TSemanticAnalyzer.CompareParameters(Sym: TSymbol; Proc: TProcFunctDecl): Boolean;
var
  i: Integer;
  Param1, Param2: TVarDecl;
begin
  // Verificar número de parámetros
  if Sym.Parameters = nil then begin
    Result := (Proc.Parameters = nil) or (Proc.Parameters.Count = 0);
    Exit;
  end;
  if (Proc.Parameters = nil) or (Sym.Parameters.Count <> Proc.Parameters.Count) then
    Exit(False);
  // Comparar cada parámetro
  for i := 0 to Sym.Parameters.Count - 1 do begin
    Param1 := TVarDecl(Sym.Parameters[i]);
    Param2 := TVarDecl(Proc.Parameters[i]);
    // Comparar nombres (opcional)
    if Param1.Name <> Param2.Name then Exit(False);
    // Comparar tipos
    if Param1.TypeDef.TypeName <> Param2.TypeDef.TypeName then Exit(False);
    // Comparar tipo de parámetro (var, const, out)
    if Param1.ParamType <> Param2.ParamType then
      Exit(False);
  end;
  Result := True;
end;
//Mensajes
procedure TSemanticAnalyzer.GenError(const txt: string; const SrcPos: TSrcPos);
begin
  Inc(FErrors);
  msg.error(lex.GetMsgInfoE(txt, srcPos));
end;
procedure TSemanticAnalyzer.Warning(const txt: string; const SrcPos: TSrcPos);
begin
  Inc(FWarnings);
  msg.warn(lex.GetMsgInfo(txt, srcPos));
end;
//Manejo de ámbitos
procedure TSemanticAnalyzer.EnterScope;
var
  NewScope: TScope;
begin
  //Crea un nuevo ámbito con el ámbito actual como padre
  NewScope := TScope.Create(FCurrentScope);
  //Registrar el hijo en el padre.
  if FCurrentScope <> nil then
    FCurrentScope.AddChild(NewScope);
  //Establece el nuevo ámbito como ámbito actual
  FCurrentScope := NewScope;
end;
procedure TSemanticAnalyzer.ExitScope;
begin
  if FCurrentScope <> nil then begin
    //La liberación se hace desde el Scope padre
    //Parent := FCurrentScope.FParent;
    //FCurrentScope.Free;
    //FCurrentScope := Parent;
    //Retornamos a al Scope padre
    FCurrentScope := FCurrentScope.FParent;
  end;
end;
procedure TSemanticAnalyzer.EnterWithScope(RecordVar: TExpression);
{Usado para entrar dentro del cuerpo de una senetencia WITH.}
var
  RecordType: TTypeDef;
  Sym: TSymbol;
  NewScope: TScope;
  i: Integer;
  FieldDecl: TVarDecl;
begin
  if RecordVar = nil then
    Exit;

  RecordType := GetTypeOf(RecordVar);
  if RecordType = nil then
    Exit;

  if not (RecordType.NodeType = ntRecordTypeDef) then
    Exit;

  // Crear nuevo ámbito para WITH
  NewScope := TScope.Create(FCurrentScope);
  if FCurrentScope <> nil then
    FCurrentScope.AddChild(NewScope);

  // Registrar los campos del registro como símbolos
  for i := 0 to TRecordTypeDef(RecordType).Fields.Count - 1 do begin
    if TRecordTypeDef(RecordType).Fields[i].NodeType = ntVarDecl then begin
      FieldDecl := TVarDecl(TRecordTypeDef(RecordType).Fields[i]);
      Sym := TSymbol.Create(FieldDecl.Name, skField);
      Sym.TypeDef := ResolveType(FieldDecl.TypeDef.TypeName);
      Sym.Declaration := FieldDecl;
      NewScope.Declare(Sym);
    end;
  end;

  FWithScope := NewScope;
  FCurrentScope := NewScope;
  FInWith := True;
end;
procedure TSemanticAnalyzer.ExitWithScope;
begin
  if FInWith and (FWithScope <> nil) then begin
    FCurrentScope := FWithScope.FParent;
    FWithScope.Free;
    FWithScope := nil;
    FInWith := False;
  end;
end;
{$endregion}
{$region "Resolución de tipos"}
function TSemanticAnalyzer.GetOrdinalValue(Expr1: TExpression): Integer;
{Esta rutina hace el parte del trabajo de un evaluador de expresiones}
var
  car: Char;
begin
  if Expr1.NodeType = ntNumberLiteral then begin
    //Los literales numéricos tienen ya actualizado su valor
    Exit(TNumberLiteral(Expr1).IntValue);
  end else if Expr1.NodeType = ntStringLiteral then begin
    //Solo los char tienen un valor ordinal
    car := TStringLiteral(Expr1).Value[1];
    Exit(ord(car));
  end else if Expr1.NodeType = ntSubranTypeDef then begin
    {Técnicamente, no existe literal subrango (solo números o caarcetres) a menos que sea
    una variable. De ser así, no es una expresión constante que se pueda evaluar}
//    if TSubranTypeDef(Expr1).BaseType = ResolveType('INTEGER') then begin
//    end else if TSubranTypeDef(Expr1).BaseType = ResolveType('CHAR') then begin
//    end else begin
//    end;
    GenError('Se esperaba una expresión constante', Expr1.SrcPos);
  end else if Expr1.NodeType = ntEnumTypeDef then begin

  end else begin
    Result := 0;  // No se puede comparar
  end;
end;
function TSemanticAnalyzer.ResolveType(const TypeName: string): TTypeDef;
{Resuelve un tipo por su nombre en la tabla de símbolos}
var
  Sym: TSymbol;
begin
  Sym := FCurrentScope.LookupRecursive(UpperCase(TypeName));
  if Sym = nil then    //No existe
    Result := nil
  else if Sym.Kind = skType then  //Es un tipo
    Result := Sym.TypeDef
  else                 //Es otra cosa
    Result := nil;
end;
function TSemanticAnalyzer.GetFinalTypeDef(TypeDef: TTypeDef): TTypeDef;
{Devuelve el tipo final de una definición de tipo. Funciona de la siguiente forma:
- Para los tipos de sistema (integer, byte, ...) devuelve el mismo tipo.
- Para las definiciones INLINE o estructurados (array of .., o record ... end) devuelve
el mismo tipo.
- En el caso de un tipo alias, debe devolver el tipo final (un tipo de sistema o una
definición INLINE).
}
var
  AliasTypeDef: TAliasTypeDef;
  BaseTypeDef: TTypeDef;
begin
  //Si es un alias, resolver el tipo base
  if TypeDef.NodeType = ntAliasTypeDef then begin
    //Es un alias, hay que resolver el nombre.
    AliasTypeDef := TAliasTypeDef(TypeDef);
    BaseTypeDef := ResolveType(AliasTypeDef.TargetType);
    //Puede que la definición enocntrada no sea fundamental.
    Result := GetFinalTypeDef(BaseTypeDef);
  end else begin
    Result := TypeDef;
  end;
end;
function TSemanticAnalyzer.ResolveTypeDef(TypeDef: TTypeDef): TTypeDef;
{Resuelve los campos "Declaration" y "FinalDef" de "TypeDef", usando la tabla de símbolos,
cuando "TypeDef" es un alias.
Devuelve una referencia al campo "FinalDef". Si no logra resolver el tipo, genera un error
y devuelve NIL.}
var
  SymType: TSymbol;
  AliasTypeDef: TAliasTypeDef;
begin
  if TypeDef.NodeType = ntAliasTypeDef then begin  //Es alias
    AliasTypeDef := TAliasTypeDef(TypeDef);
    //Busca el tipo por nombre
    SymType := FCurrentScope.LookupRecursive(UpperCase(AliasTypeDef.TargetType));
    if (SymType <> nil) and (SymType.Kind = skType) then begin
      //Encontramos la declaración del tipo
      AliasTypeDef.Declaration := TTypeDecl(SymType.Declaration);
      //Resolvemos la definición final del tipo
      AliasTypeDef.FinalDef := GetFinalTypeDef(SymType.TypeDef);
      Result := AliasTypeDef.FinalDef;
    end else begin
      GenError('Tipo desconocido: ' + AliasTypeDef.TargetType, TypeDef.SrcPos);
      Result := Nil;
    end;
  end else begin
    //Debe ser definición INLINE.
    Result := TypeDef;   //La definición es el mismo tipo (arreglo, registro, ...).
  end;
end;
function TSemanticAnalyzer.GetTypeOf(Expr: TExpression): TTypeDef;
{Devuelve el tipo de una expresión.  **** Esta función debe desaparecer ***}
var
  Sym: TSymbol;
  ArrayVarType, RecordVarType: TTypeDef;
  ArrayType: TArrayTypeDef;
  Fields: TASTNodeList;
  FieldAccess: TFieldAccess;
  i: Integer;
  FieldDecl: TVarDecl;
begin
  if Expr = nil then Exit(nil);
  case Expr.NodeType of
    ntNumberLiteral: begin
      Result := Expr.ExpTypeDef;  //La expresión ya debe haber sido visitada
    end;
    ntBooleanLiteral:
      Result := Expr.ExpTypeDef;  //La expresión ya debe haber sido visitada
    ntStringLiteral:
      Result := Expr.ExpTypeDef;  //La expresión ya debe haber sido visitada
    ntIdentifierRef: begin
      Result := Expr.ExpTypeDef;  //La expresión ya debe haber sido visitada
    end;
    ntBinaryOp: begin
      Result := Expr.ExpTypeDef;  //La expresión ya debe haber sido visitada
    end;
    ntUnaryOp: begin
      Result := Expr.ExpTypeDef;  //La expresión ya debe haber sido visitada
    end;
    ntProcFunctCall: begin
      Result := Expr.ExpTypeDef;  //La expresión ya debe haber sido visitada
    end;
    ntFieldAccess: begin
      Result := Expr.ExpTypeDef;  //La expresión ya debe haber sido visitada
    end;
    ntArrayRef: begin
      Result := Expr.ExpTypeDef;  //La expresión ya debe haber sido visitada
    end;
    ntPointerDeref: begin
      Result := Expr.ExpTypeDef;  //La expresión ya debe haber sido visitada
    end;
    ntPointerLiteral:
      Result := TYPE_POINTR;
    else
      Result := nil;
  end;
end;
function TSemanticAnalyzer.AreTypesCompatible(TypeDef1, TypeDef2: TTypeDef): Boolean;
{Analiza la compatibilidad de tipos para asignación o comparación}
var
  Base1, Base2: TTypeDef;
  SimpleType1, SimpleType2: TSimpleTypeDef;
  Ptr1, Ptr2: TPointerTypeDef;
begin
  if (TypeDef1 = nil) or (TypeDef2 = nil) then Exit(False);
  if TypeDef1 = TypeDef2 then Exit(True);

  //Obtenemos los tipos base
  Base1 := TypeDef1.GetFinalDef;
  if Base1 = Nil then Exit(false);
  if Base1.NodeType = ntSubranTypeDef then Base1 := TSubranTypeDef(Base1).BaseType;

  Base2 := TypeDef2.GetFinalDef;
  if Base2 = Nil then Exit(false);
  if Base2.NodeType = ntSubranTypeDef then Base2 := TSubranTypeDef(Base2).BaseType;

  if Base1 = Base2 then Exit(True);

  //=== Tipos Simples ===
  if (Base1.NodeType = ntSimpleTypeDef) and (Base2.NodeType = ntSimpleTypeDef) then begin
    SimpleType1 := TSimpleTypeDef(Base1);
    SimpleType2 := TSimpleTypeDef(Base2);
    //Numéricos: todos compatibles entre sí
    if SimpleType1.IsNumeric and SimpleType2.IsNumeric then
      Exit(True);
    //Strings
    if (SimpleType1 = TYPE_STRING) and (SimpleType2 = TYPE_STRING) then
      Exit(True);
    //Booleanos
    if (SimpleType1 = TYPE_BOOL) and (SimpleType2 = TYPE_BOOL) then
      Exit(True);
    //Char
    if (SimpleType1 =TYPE_CHAR) then
      if SimpleType2 =TYPE_CHAR then begin
        Exit(True);
      end else if SimpleType2 = TYPE_STRING then begin
        //*** Esto solo es válido si el operando2 es literal de 1 caracter, como 'A'.
        Exit(True);
      end else begin
        Exit(False);
      end;
  end;

  //=== Enumerados ===
  if (Base1.NodeType = ntEnumTypeDef) and (Base2.NodeType = ntEnumTypeDef) then
    Exit(Base1 = Base2);

  //=== Arreglos ===
  //if (Base1.NodeType = ntArrayTypeDef) and (Base2.NodeType = ntArrayTypeDef) then begin
  //  Arr1 := TArrayTypeDef(Base1);
  //  Arr2 := TArrayTypeDef(Base2);
  //  // Compatibles si tienen el mismo número de dimensiones y el mismo tipo de elementos
  //  if (Arr1.IndexRanges.Count = Arr2.IndexRanges.Count) then
  //    Exit(AreTypesCompatible(GetElementType(Arr1), GetElementType(Arr2)));
  //end;

  //=== Records ===
  if (Base1.NodeType = ntRecordTypeDef) and (Base2.NodeType = ntRecordTypeDef) then
    Exit(Base1 = Base2);

  //=== Punteros ===
  if Base1.NodeType = ntPointerTypeDef then begin
    if (Base2.NodeType = ntPointerTypeDef) then begin
      //Ambas expresiones son punteros
      Ptr1 := TPointerTypeDef(Base1);
      Ptr2 := TPointerTypeDef(Base2);
      Exit(AreTypesCompatible(Ptr1.TargetTypeDef, Ptr2.TargetTypeDef));
    end else if Base2 = TYPE_POINTR then begin
      //Puntero contra literal (Por ahora solo NIL)
      Exit(True);
    end else begin
      //Puntero contra otra cosa.
      Exit(False);
    end;
  end else if Base1 = TYPE_POINTR then begin
    if (Base2.NodeType = ntPointerTypeDef) then begin
      //Literal contra puntero  (Por ahora solo NIL)
      Exit(True);
    end else if (Base2 = TYPE_POINTR) then begin
      //Literal contra literal (Por ahora solo NIL)
      Exit(True);
    end else begin
      //Literal contra otra cosa.
      Exit(False);
    end;;
  end;
  //=== Subrangos ===
  if (Base1.NodeType = ntSubranTypeDef) and (Base2.NodeType = ntSubranTypeDef) then
    Exit(True);  // Todos los subrangos son compatibles entre sí

  //=== Conjuntos ===
  if Base1.NodeType = ntSetTypeDef then begin
//     //A la izquierda tenemos un conjunto
//    if Base2.NodeType = ntSetTypeDef then begin
//      //A la derecha tenemos otro conjunto.
//      for i := 0 to SetLit.Values.Count - 1 do begin
//        Elem := SetLit.Values[i];
//        if Elem.NodeType = ntValueRange then begin
//          // Es un rango: verificar que ambos extremos sean compatibles con el tipo base
//          Range := TValueRange(Elem);
//          if not IsExpressionCompatibleWithSetBase(Range.LowExpr, TargetSetType) then
//            Error('Elemento fuera del rango del conjunto', Range.LowExpr.SrcPos);
//          if not IsExpressionCompatibleWithSetBase(Range.HighExpr, TargetSetType) then
//            Error('Elemento fuera del rango del conjunto', Range.HighExpr.SrcPos);
//        end else begin
//          //Es un elemento simple
//          if not IsExpressionCompatibleWithSetBase(Elem, TargetSetType) then
//            Error('Elemento incompatible con el conjunto', Elem.SrcPos);
//        end;
//      end;
//    end else if Base2.NodeType = ntSetLiteral then begin
//      //A la derecha tenemos un literal de conjunto.
//
//    end;
  end;
  //No se encuentra compatibilidad
  Result := False;
end;
function TSemanticAnalyzer.GetLengthType(Argument: TExpression): TTypeDef;
{Analiza el argumento y devuelve el tipo de dato que debe devolver la función del sistema
Length(). Este tipo puede ser BYTE o INTEGER. }
var
  FinalType, ArgType: TTypeDef;
  ArrayType: TArrayTypeDef;
begin
  ArgType := Argument.ExpTypeDef;
  if ArgType = nil then begin
    GenError('No se puede determinar el tipo del argumento.', Argument.SrcPos);
    Exit(TYPE_INTEG);
  end;
  FinalType := ArgType.GetFinalDef;
  if FinalType = nil then begin
    GenError('No se puede determinar el tipo del argumento.', ArgType.SrcPos);
    Exit(TYPE_INTEG);
  end;
  if FinalType = TYPE_STRING then begin
    //Caso 1: STRING → máximo 255, siempre BYTE
    Exit(TYPE_BYTE);
  end else if FinalType.NodeType = ntArrayTypeDef then begin
    //Caso 2: arreglo → usar NElements (ya calculado en VisitArrayTypeDef)
    ArrayType := TArrayTypeDef(FinalType);
    if ArrayType.IsDynamic then
      Exit(TYPE_INTEG);
    if ArrayType.NElements <= 255 then
      Exit(TYPE_BYTE)
    else
      Exit(TYPE_INTEG);
  end else begin
    GenError('LENGTH solo acepta cadenas o arreglos.', ArgType.SrcPos);
    Exit(TYPE_INTEG);
  end;
end;
{$endregion}
{$region "Registro de símbolos"}
procedure TSemanticAnalyzer.RegisterVarDecl(VarDecl: TVarDecl);
var
  Sym: TSymbol;
begin
  // Verificar duplicado
  if FCurrentScope.Lookup(VarDecl.Name) <> nil then begin
    GenError('Variable duplicada: ' + VarDecl.Name, VarDecl.SrcPos);
    Exit;
  end;
  //Crea símbolo
  Sym := TSymbol.Create(VarDecl.Name, skVariable);
  Sym.TypeDef := VarDecl.TypeDef;
  Sym.Declaration := VarDecl;
  FCurrentScope.Declare(Sym);
  //Resuelve tipo. si es un alias.
  ResolveTypeDef(VarDecl.TypeDef);
end;
procedure TSemanticAnalyzer.RegisterConstDecl(ConstDecl: TConstDecl);
var
  Sym: TSymbol;
  TypeDef: TTypeDef;
begin
  //Verifica si es duplicado.
  if FCurrentScope.Lookup(ConstDecl.Name) <> nil then begin
    GenError('Constante duplicada: ' + ConstDecl.Name, ConstDecl.SrcPos);
    Exit;
  end;
  //Solo crea el símbolo por ahora.
  Sym := TSymbol.Create(ConstDecl.Name, skConstant);
  Sym.TypeDef := ConstDecl.TypeDef;
  Sym.Declaration := ConstDecl;
  FCurrentScope.Declare(Sym);
end;
procedure TSemanticAnalyzer.RegisterProcDecl(ProcFunctDecl: TProcFunctDecl);
{Registra las declaraciones de procedimientos/funciones, pero sin analizar el cuerpo, aún.}
var
  Sym: TSymbol;
  i: Integer;
  Param: TVarDecl;
begin
  //Verifica si es una declaración duplicada
  Sym := FCurrentScope.Lookup(ProcFunctDecl.Name);
  if Sym <> nil then begin
    if Sym.IsForward and not ProcFunctDecl.IsForward then begin
      //Es la implementación de un FORWARD.
      //Verificamos que los parámetros coincidan.
      if not CompareParameters(Sym, ProcFunctDecl) then begin
        GenError('La implementación de ' + ProcFunctDecl.Name +
              ' no coincide con la declaración FORWARD', ProcFunctDecl.SrcPos);
        Exit;
      end;
      //Actualizar el símbolo con la implementación
      Sym.Declaration := ProcFunctDecl;
      Sym.IsForward := False;
      Exit;
    end else begin
      //Duplicado real
      GenError('Procedimiento/Función duplicado: ' + ProcFunctDecl.Name, ProcFunctDecl.SrcPos);
      Exit;
    end;
  end;
  //Es un símbolo (proc/función) nuevo. Hay que crearlo.
  if ProcFunctDecl.IsFunction then
    Sym := TSymbol.Create(ProcFunctDecl.Name, skFunction)
  else
    Sym := TSymbol.Create(ProcFunctDecl.Name, skProcedure);
  Sym.Declaration := ProcFunctDecl;
  Sym.IsForward := ProcFunctDecl.IsForward;
  //Registrar parámetros (solo para validación, no se declaran en el ámbito global)
  if ProcFunctDecl.Parameters <> nil then begin
    Sym.Parameters := TASTNodeList.Create(False);   //No debe liberar los nodos parámetro, porque ya los hace el AST.
    for i := 0 to ProcFunctDecl.Parameters.Count - 1 do begin
      Param := TVarDecl(ProcFunctDecl.Parameters[i]);
      Sym.Parameters.Add(Param);
    end;
  end;
  //Tipo de retorno para funciones
  if ProcFunctDecl.IsFunction then begin
    Sym.ReturnType := ProcFunctDecl.ReturnTypeDef;
    //Resuelve si es un alias
    ResolveTypeDef(ProcFunctDecl.ReturnTypeDef);
  end;
  FCurrentScope.Declare(Sym);
end;
procedure TSemanticAnalyzer.RegisterTypeDecl(TypeDecl: TTypeDecl);
{Registra el nombre de un tipo a partir de una declaración de un tipo.
Notar que el registro solo consiste en guardar el nombre y la definición, tal cual se
encuentra, en la tabla de símbolos. El análisis detallado de la definición del tipo de
realizará posteriormente, en la visita a la declaración.}
var
  Sym: TSymbol;
begin
  if TypeDecl.Name = '' then Exit; // Tipo anónimo (inline)
  //Verifica duplicado
  if FCurrentScope.Lookup(TypeDecl.Name) <> nil then begin
    GenError('Tipo duplicado: ' + TypeDecl.Name, TypeDecl.SrcPos);
    Exit;
  end;
  //Registra el nombre del tipo
  Sym := TSymbol.Create(TypeDecl.Name, skType);
  Sym.TypeDef := TypeDecl.Definition;
  Sym.Declaration := TypeDecl;
  FCurrentScope.Declare(Sym);
end;
procedure TSemanticAnalyzer.RegisterDeclarations(Decls: TASTNodeList);
var
  i: Integer;
  Node: TASTNode;
begin
  if Decls = nil then Exit;
  for i := 0 to Decls.Count - 1 do begin
    Node := Decls[i];
    case Node.NodeType of
      ntVarDecl:
        RegisterVarDecl(TVarDecl(Node));
      ntConstDecl:
        RegisterConstDecl(TConstDecl(Node));
      ntProcFunctDecl:
        RegisterProcDecl(TProcFunctDecl(Node));
      ntTypeDecl:
        RegisterTypeDecl(TTypeDecl(Node));
    end;
  end;
end;
{$endregion}
{$region "Visitantes de declaraciones"}
procedure TSemanticAnalyzer.VisitVarDecl(VarDecl: TVarDecl);
{Visita a una variable para validar la asignación inicial y el caso ABSOLUTE.}
var
  InitType, VarType: TTypeDef;
begin
  //Visita el tipo de la variable (para resolver alias, validar rangos, etc.)
  if VarDecl.TypeDef <> nil then
    VisitNode(VarDecl.TypeDef);
  //Verifica inicialización
  if VarDecl.initVal <> nil then begin
    VisitNode(VarDecl.initVal);
    InitType := VarDecl.initVal.ExpTypeDef;
    VarType := VarDecl.TypeDef;
    if not AreTypesCompatible(VarType, InitType) then
      GenError('Tipo de inicialización incompatible para: ' + VarDecl.Name, VarDecl.SrcPos);
  end;
  //Verifica ABSOLUTE
  if VarDecl.hasAdic = DEC_ABSOL then begin
    if VarDecl.absAddr = nil then begin
      GenError('Dirección ABSOLUTE no especificada', VarDecl.SrcPos);
    end else begin
      VisitNode(VarDecl.absAddr);
    end;
  end;
end;
procedure TSemanticAnalyzer.VisitConstDecl(ConstDecl: TConstDecl);
var
  Sym: TSymbol;
begin
  //Visita el tipo declarado, si existe
  if ConstDecl.HasType then begin
    VisitNode(ConstDecl.TypeDef);  //Resuelve tipo
  end;
  //Verifica que el valor sea constante
  if ConstDecl.Value <> nil then begin
    VisitNode(ConstDecl.Value);
  end;
  //Verifica que sea constante
  //if not IsConstExpr(ConstDecl.Value) then begin
  //  GenError('El valor de la constante debe ser constante', ConstDecl.SrcPos);
  //end;
  //Actualiza el tipo del símbolo si no tenía tipo declarado. Aquí se tiene que buscar
  //el símbolo porque no se tiene una referencia directa.
  if not ConstDecl.HasType and (ConstDecl.Value <> nil) then begin
    Sym := FCurrentScope.Lookup(ConstDecl.Name);
    if Sym <> nil then
      Sym.TypeDef := ConstDecl.Value.ExpTypeDef;
  end;
end;
procedure TSemanticAnalyzer.VisitProcFunctDecl(ProcFunctDecl: TProcFunctDecl);
var
  i: Integer;
  Param: TVarDecl;
  Sym, SelfSym, FieldSym: TSymbol;
  OldProcedure: TProcFunctDecl;
  Field, Node: TASTNode;
  Decls: TASTNodeList;
begin
  if ProcFunctDecl.IsForward then Exit;
  OldProcedure := FCurrentProcedure;
  FCurrentProcedure := ProcFunctDecl;
  EnterScope;
  try
    //Registrar los parámetros en el ámbito local.
    if ProcFunctDecl.Parameters <> nil then begin
      for i := 0 to ProcFunctDecl.Parameters.Count - 1 do begin
        Param := TVarDecl(ProcFunctDecl.Parameters[i]);
        //Registra el parámetro
        Sym := TSymbol.Create(Param.Name, skParameter);
        Sym.TypeDef := Param.TypeDef;
        Sym.Declaration := Param;
        FCurrentScope.Declare(Sym);
        //Visita para validar y resolver los tipos.
        VisitNode(Param.TypeDef);
      end;
    end;
    //Validamos si estamos en un método
    if ProcFunctDecl.IsMethod and (ProcFunctDecl.RecordType <> nil) then begin
      //Es un método de RECORD. Registramos "Self".
      SelfSym := TSymbol.Create('SELF', skParameter);
      SelfSym.TypeDef := ProcFunctDecl.RecordType;
      SelfSym.IsSelf := True;
      FCurrentScope.Declare(SelfSym);
      //Registramos los campos del record como accesibles
      for Field in ProcFunctDecl.RecordType.Fields do begin
        if Field is TVarDecl then begin
          FieldSym := TSymbol.Create(TVarDecl(Field).Name, skField);
          FieldSym.TypeDef := ResolveType(TVarDecl(Field).TypeDef.TypeName);
          FieldSym.Declaration := Field;
          FCurrentScope.Declare(FieldSym);
        end;
      end;
    end;
//    //Analiza el tipo de retorno
    if ProcFunctDecl.ReturnTypeDef <> Nil then begin
      VisitNode(ProcFunctDecl.ReturnTypeDef);
    end;
    //Analiza las declaraciones locales.
    Decls := ProcFunctDecl.Declarations;
    if Decls <> nil then begin
      RegisterDeclarations(Decls);
      //Visita declaraciones de tipos, variables y constantes (segunda pasada)
       for Node in Decls do begin
         if Node.NodeType in [ntTypeDecl, ntVarDecl, ntConstDecl] then begin
           VisitNode(Node);
         end;
       end;
       //Visita los cuerpos de procedimientos/funciones anidados
       for Node in Decls do begin
         if Node.NodeType = ntProcFunctDecl then begin
           if not TProcFunctDecl(Node).IsForward then
             VisitProcFunctDecl(TProcFunctDecl(Node));
         end;
       end;
    end;
    //Analiza el cuerpo
    if ProcFunctDecl.Body <> nil then begin
      VisitBlock(ProcFunctDecl.Body);
    end;
  finally
    ExitScope;
    FCurrentProcedure := OldProcedure;
  end;
end;
procedure TSemanticAnalyzer.VisitTypeDecl(TypeDecl: TTypeDecl);
{Visitante para las declaraciones de tipos. Lo que nos interesa aquí, es visitar las
definiciones de los tipos, porque la valiación de duplicidad en los nombres, ya la hizo
RegisterTypeDecl().}
begin
  //Definiciones de Tipos
  VisitNode(TypeDecl.Definition);
end;
//Definiciones de tipos
procedure TSemanticAnalyzer.VisitAliasTypeDef(AliasTypeDef: TAliasTypeDef);
{Visita declaraciones de tipos sismples.}
begin
  //El tipo ya fue registrado en la tabla de símbolos. Solo falta resolver la definición
  //para los casos alias.
  ResolveTypeDef(AliasTypeDef);
  if AliasTypeDef.FinalDef = Nil then Exit;  //Se produjo un error
  //Hereda los atributos del tipo al que apunta
  AliasTypeDef.IsNumeric := AliasTypeDef.FinalDef.IsNumeric;
  AliasTypeDef.IsOrdinal := AliasTypeDef.FinalDef.IsOrdinal;
end;
procedure TSemanticAnalyzer.VisitArrayTypeDef(ArrayType: TArrayTypeDef);
var
  Index: TTypeDef;
  i: Integer;
  TotalElements: Int64;
begin
  //Visita el tipo de elementos para validar y resolver los tipos.
  VisitNode(ArrayType.ElemTypeDef);

  //Visita y valida cada índice, y calcula el número total de elementos.
  TotalElements := 1;
  for i := 0 to ArrayType.ArrayIndexes.Count - 1 do begin
    Index := ArrayType.ArrayIndexes[i];
    VisitNode(Index);
    Index := Index.GetFinalDef;
    //Verificar que sea ordinal
    if not Index.IsOrdinal then begin
      GenError('Se esperaba un índice ordinal.', Index.SrcPos)
    end;

    //Calcular el número de valores de esta dimensión
    if Index.NodeType = ntSubranTypeDef then begin
      //Es un subrango: usar NValues (ya calculado)
      TotalElements := TotalElements * TSubranTypeDef(Index).NValues;
    end else if Index.NodeType = ntEnumTypeDef then begin
      //Es un enumerado: usar el número de valores
      TotalElements := TotalElements * TEnumTypeDef(Index).Values.Count;
    end else if Index.NodeType = ntSimpleTypeDef then begin
      //Es un tipo simple (por ejemplo, byte, char). No se puede saber el número
      //de elementos sin conocer el rango, así que usamos el rango completo del tipo.
      if Index = TYPE_BYTE then
        TotalElements := TotalElements * 256
      else if Index = TYPE_CHAR then
        TotalElements := TotalElements * 256
      else if Index = TYPE_BOOL then
        TotalElements := TotalElements * 2
      else begin
        GenError('No se puede determinar el número de elementos del índice', Index.SrcPos);
        Continue;
      end;
    end else begin
      GenError('Tipo de índice no soportado', Index.SrcPos);
      Continue;
    end;
  end;
  //Guardar el número de elementos
  ArrayType.NElements := TotalElements;
end;
procedure TSemanticAnalyzer.VisitRecordTypeDef(RecordType: TRecordTypeDef);
var
  i, j: Integer;
  Branch: TVariantBranch;
  astNode: TASTNode;
  Field : TVarDecl;
begin
  //Analiza los campos del registro
  for astNode in RecordType.Fields do begin
    if astNode.NodeType = ntVarDecl then begin
      Field := TVarDecl(astNode);
      //Visita para validar y resolver los tipos alias directos o anidados.
      VisitNode(Field.TypeDef);
    end;
  end;
  //Visita campo selector, si existe
  VisitNode(RecordType.VarSelector);
  //Analiza variantes
  if RecordType.Branches <> nil then begin
    for i := 0 to RecordType.Branches.Count - 1 do begin
      Branch := RecordType.Branches[i];
      //Analiza selectores
      for j := 0 to Branch.SelectorValues.Count - 1 do begin
        VisitNode(Branch.SelectorValues[j]);
      end;
      //Analiza campos
      for astNode in Branch.Fields do begin
        if astNode.NodeType = ntVarDecl then begin
          Field := TVarDecl(astNode);
          //Visita para validar y resolver los tipos alias directos o anidados.
          VisitNode(Field.TypeDef);
        end;
      end;
    end;
  end;
end;
procedure TSemanticAnalyzer.VisitEnumTypeDef(EnumType: TEnumTypeDef);
var
  i: Integer;
  ValueName: String;
  Sym: TSymbol;
begin
  EnumType.IsOrdinal := True;   //Todos los enumerados son ordinales
  //Registra cada valor del enumerado como símbolo.
  for i := 0 to EnumType.Values.Count - 1 do begin
    ValueName := EnumType.Values[i];
    //Verifica duplicado
    if FCurrentScope.Lookup(ValueName) <> nil then begin
      GenError('Valor de enumerado duplicado: ' + ValueName, EnumType.SrcPos)
    end else begin
      //Crea símbolo para el valor del enumerado
      Sym := TSymbol.Create(ValueName, skEnumValue);
      Sym.TypeDef := EnumType;     //El tipo del valor es el enumerado mismo
      Sym.Declaration := EnumType;
      Sym.TypeDefOwner := False; //No es propietario del tipo
      Sym.OrdinalValue := i;        //Valor ordinal del enumerado
      FCurrentScope.Declare(Sym);
    end;
  end;
end;
procedure TSemanticAnalyzer.VisitSubrangeTypeDef(SubrangeType: TSubranTypeDef);
{Visita los límites del rango y actualiza los campos "BaseType" y "NValues" de
"SubrangeType".}
var
  val1, val2: Integer;
  expr1, expr2, constExpres: TExpression;
  enumVal1, enumVal2: String;
  EnumTypeDef: TEnumTypeDef;
  identSymb: TSymbol;
begin
  SubrangeType.IsOrdinal := True;  //Todos los subrangos son ordinales
  expr1 := SubrangeType.LowExpr;
  expr2 := SubrangeType.HighExpr;
  //Detectar el tipo base del subrango
  if expr1.NodeType = ntNumberLiteral then begin
    //Los límites deben ser numéricos (10..12).
    VisitNumberLiteral(TNumberLiteral(expr1));   //Analiza límite
    //Asigna el tipo base por defecto para los números enteros.
    SubrangeType.BaseType := TYPE_INTEG;
    if expr2.NodeType = ntNumberLiteral then begin
      VisitNumberLiteral(TNumberLiteral(expr2));   //Analiza límite
      SubrangeType.IsNumeric := True;  //Se considera numérico
      //Valida el tipo de números de los límites
      if TNumberLiteral(expr1).Kind <> nkInteger then begin
        GenError('Se esperaba una expresión entera.', expr1.SrcPos);
        Exit;
      end;
      if TNumberLiteral(expr2).Kind <> nkInteger then begin
        GenError('Se esperaba una expresión entera.', expr2.SrcPos);
        Exit;
      end;
      val1 := TNumberLiteral(expr1).IntValue;
      val2 := TNumberLiteral(expr2).IntValue;
      SubrangeType.NValues := val2 - val1 + 1;
    end else if expr2.NodeType = ntIdentifierRef then begin
      identSymb := VisitIdentifierRef(TIdentifierRef(expr2));
      if identSymb = Nil then Exit;   //Si es NIL, ya se generó el mensaje de error.
      //Debe ser una constante con nombre
      if (identSymb.Kind<>skConstant) or (identSymb.Declaration.NodeType<>ntConstDecl) then begin
        GenError('Se esperaba una constante.', expr2.SrcPos);
        Exit;
      end;
      //Valida que la constante sea numérica
      constExpres := TConstDecl(identSymb.Declaration).Value;
      // Calcular el valor de la constante ???

    end else begin
      GenError('El límite superior debe ser numérico.', expr2.SrcPos);
      Exit;
    end;
  end else if expr1.NodeType = ntStringLiteral then begin
    //Los límites deben ser caracteres ('a'..'z'), el tipo base es CHAR.
    VisitNode(expr2);   //Analiza límite
    SubrangeType.BaseType := TYPE_CHAR;
    if expr2.NodeType = ntStringLiteral then begin
      //Valida que las cadenas de los límites tengan la longitud apropiada
      if length(TStringLiteral(expr1).Value) <> 1 then begin
        GenError('Se esperaba un caracter.', expr1.SrcPos);
        Exit;
      end;
      if length(TStringLiteral(expr2).Value) <> 1 then begin
        GenError('Se esperaba un caracter.', expr2.SrcPos);
        Exit;
      end;
      val1 := ord(TStringLiteral(expr1).Value[1]);
      val2 := ord(TStringLiteral(expr2).Value[1]);
      SubrangeType.NValues := val2 - val1 + 1;
    end else begin
      GenError('El límite superior debe ser un caracter.', expr2.SrcPos);
      Exit;
    end;
  end else if expr1.NodeType = ntIdentifierRef then begin
    //Los límites debe ser enumerados (rojo..verde) o constantes numéricas.
    VisitNode(expr1);   //Analiza límite
    VisitNode(expr2);   //Analiza límite
    //Se usa el mismo tipo de los límites para el tipo base
    SubrangeType.BaseType := expr1.ExpTypeDef;
    //Valida si se identificaron a los límites
    if expr1.ExpTypeDef = Nil then Exit;   //Ya se debe haber generado el mensaje de error.
    if expr2.ExpTypeDef = Nil then Exit;   //Ya se debe haber generado el mensaje de error.
    //Valida que el límite inferior sea enumerado.
    if expr1.ExpTypeDef.NodeType <> ntEnumTypeDef then begin
      GenError('Se esperaba un valor enumerado.', expr1.SrcPos);
      Exit;
    end;
    //Valida que los límites sean del mismo tipo enumerado
    if expr1.ExpTypeDef <> expr2.ExpTypeDef then begin
      GenError('Tipos enumerados incompatibles', expr2.SrcPos);
      Exit;
    end;
    if expr2.NodeType = ntIdentifierRef then begin
      enumVal1 := TIdentifierRef(expr1).Name;
      enumVal2 := TIdentifierRef(expr2).Name;
      EnumTypeDef := TEnumTypeDef(expr1.ExpTypeDef);
//      if not EnumTypeDef.Values.Find(enumVal1, val1) then begin  //**** Debería evitarse buscar aquí el ordinal
//        //No debería pasar si se ha identificado que "expr1" es enumerado.
//        Error('Valor enumerado no encontrado', expr1.SrcPos);
//      end;
//      if not EnumTypeDef.Values.Find(enumVal2, val2) then begin
//        //No debería pasar si se ha identificado que "expr2" es enumerado.
//        Error('Valor enumerado no encontrado', expr2.SrcPos);
//      end;
    end else begin
      GenError('El límite superior debe ser un enumerado.', expr2.SrcPos);
      Exit;
    end;
  end else begin
    //Debe ser alguna otro valor. No debería pasar.
    VisitNode(expr1);
    VisitNode(expr2);
    GenError('Se esperaba un entero o caracter.', expr1.SrcPos);
  end;
  //Valida el orden
  if val2 < val1 then begin
    GenError('El límite inferior debe ser menor o igual al límite superior',
          SubrangeType.SrcPos);
  end
end;
procedure TSemanticAnalyzer.VisitPointerTypeDef(PointerType: TPointerTypeDef);
begin
  //Visita para validar y resolver los tipos alias directos o anidados.
  VisitNode(PointerType.TargetTypeDef);
end;
procedure TSemanticAnalyzer.VisitSetTypeDef(SetType: TSetTypeDef);
begin
  //Visita para validar y resolver los tipos alias directos o anidados.
  VisitNode(SetType.ElementType);
  //Verificar si el tipo es válido para un conjunto.
  {Como nuestro compilador está diseñado para CPU de 8 bits, por eficiencia, limitaremos
  la cantidad de elementos a 16 (usando 1 bytes a lo más). Eso excluye a SET OF CHAR o
  SET OF BYTE, y solo podemos soportar conjuntos de enumerados o subrangos cortos: SET OF
  enum_corto;}
  if SetType.ElementType.NodeType = ntEnumTypeDef then begin
    SetType.BaseType := SetType.ElementType;  //El tipo base es un enumerado
    if TEnumTypeDef(SetType.ElementType).Values.Count>16 then begin
      GenError('Se excede el número de elementos permitido para un conjunto.', SetType.SrcPos)
    end;
  end else if SetType.ElementType.NodeType = ntSubranTypeDef then begin
    SetType.BaseType := TSubranTypeDef(SetType.ElementType).BaseType;  //El tipo base es el tipo base del subrango
    if TSubranTypeDef(SetType.ElementType).NValues>16 then begin
      GenError('Se excede el número de elementos permitido para un conjunto.', SetType.SrcPos)
    end;
  end else if SetType.ElementType.NodeType = ntSimpleTypeDef then begin

  end else if SetType.ElementType.NodeType = ntAliasTypeDef then begin

  end else begin

  end;
end;
{$endregion}
{$region "Visitantes de expresiones"}
procedure TSemanticAnalyzer.VisitNumberLiteral(NumLit: TNumberLiteral);
begin
  //Nada que verificar, los literales son siempre correctos.
  //Solo resolvemos el tipo
  if NumLit.IsInteger then begin
    if (NumLit.IntValue >=0) and (NumLit.IntValue <=255) then begin
      NumLit.ExpTypeDef := TYPE_BYTE;
    end else begin
      NumLit.ExpTypeDef := TYPE_INTEG
    end;
  end else begin
    NumLit.ExpTypeDef := TYPE_REAL;
  end;
end;
procedure TSemanticAnalyzer.VisitBooleanLiteral(BoolLit: TBooleanLiteral);
begin
  //Nada que verificar.
  BoolLit.ExpTypeDef := TYPE_BOOL;
end;
procedure TSemanticAnalyzer.VisitStringLiteral(StrLit: TStringLiteral);
begin
  //Nada que verificar
  if length(StrLit.Value) = 1 then begin
    StrLit.ExpTypeDef := TYPE_CHAR;
  end else begin
    StrLit.ExpTypeDef := TYPE_STRING;
  end;
end;
procedure TSemanticAnalyzer.VisitArrayLiteral(ArrayLit: TArrayLiteral);
var
  i: Integer;
begin
  for i := 0 to ArrayLit.Values.Count - 1 do
    VisitNode(ArrayLit.Values[i]);
end;
procedure TSemanticAnalyzer.VisitRecordLiteral(RecordLit: TRecordLiteral);
var
  i: Integer;
  Init: TFieldInitializer;
begin
  for i := 0 to RecordLit.FieldInitializers.Count - 1 do begin
    Init := RecordLit.FieldInitializers[i];
    VisitNode(Init.Value);
  end;
end;
procedure TSemanticAnalyzer.VisitPointerLiteral(PointerLit: TPointerLiteral);
begin
  //"Nil" es válido para cualquier puntero
  PointerLit.ExpTypeDef := TYPE_POINTR;
end;
procedure TSemanticAnalyzer.VisitSetLiteral(SetLit: TSetLiteral);
var
  i: Integer;
  ElemType: TTypeDef;
begin
  //Visita y valida cada uno de los elementos
  for i := 0 to SetLit.Values.Count - 1 do begin
    VisitNode(SetLit.Values[i]);
    //Verificar que sea ordinal (los conjuntos solo aceptan ordinales)
    ElemType := SetLit.Values[i].ExpTypeDef;
    if (ElemType <> nil) and (not ElemType.IsOrdinal) then
      GenError('Los elementos de un conjunto deben ser ordinales', SetLit.Values[i].SrcPos);
  end;
  //Asigna el tipo SET genérico para el literal. BaseType se resolverá en el contexto.
  SetLit.ExpTypeDef := TYPE_SET;  //Tipo predefinido genérico
end;
function TSemanticAnalyzer.VisitIdentifierRef(IdentRef: TIdentifierRef): TSymbol;
{Visita un nodo de tipo "ntIdentifierRef".
Devuelve una referencia a su entrada en la tabla de símbolos. Si no encuentra al
identificador, devuelve NIL}
var
  Sym: TSymbol;
begin
  //Busca el nombre del identificador.
  Sym := FCurrentScope.LookupRecursive(IdentRef.Name);
  if Sym = nil then begin
    GenError('Identificador no declarado: ' + IdentRef.Name, IdentRef.SrcPos);
    Exit(nil);
  end;
  //Enlaza a la declaración.
  IdentRef.Declaration := Sym.Declaration;

  //Actualiza el tipo de la expresión según el tipo de símbolo
  case Sym.Kind of
    skVariable, skParameter, skField:
      IdentRef.ExpTypeDef := Sym.TypeDef;
    skConstant:
      IdentRef.ExpTypeDef := Sym.TypeDef;
    skEnumValue:
      IdentRef.ExpTypeDef := Sym.TypeDef;
    skFunction:
      begin
        //Función sin paréntesis.
        IdentRef.ExpTypeDef := Sym.ReturnType;
      end;
    skProcedure:
      begin
        // Procedimiento sin paréntesis: verificaciones adicionales
        IdentRef.ExpTypeDef := nil;  // Los procedimientos no devuelven valor
      end;
    skType:
      GenError('Un tipo no puede usarse como expresión', IdentRef.SrcPos);
  end;
  Exit(Sym);
end;
procedure TSemanticAnalyzer.VisitBinaryOp(BinOp: TBinaryOp);
var
  LeftType, RightType: TTypeDef;
begin
  // Analizar operandos
  VisitNode(BinOp.Left);
  VisitNode(BinOp.Right);
  //Obtiene los tipos de los operandos
  LeftType := BinOp.Left.ExpTypeDef;
  if LeftType = Nil then begin
    //Error('No se puede determinar el tipo del operando', BinOp.Left.SrcPos);  ***Para no saturar de mensajes
    Exit;
  end;
  RightType := BinOp.Right.ExpTypeDef;
  if RightType = Nil then begin
    //Error('No se puede determinar el tipo del operando', BinOp.Right.SrcPos);
    Exit;
  end;
  //Lee las definiciones finales de tipos
  LeftType := LeftType.GetFinalDef;
  RightType := RightType.GetFinalDef;
  //Verifica las operaciones
  if ((LeftType = TYPE_STRING) or (LeftType = TYPE_CHAR)) and (BinOp.Op = '+') then begin
    //Caso especial.
    if (RightType = TYPE_STRING) or (RightType = TYPE_CHAR) then begin
       //Concatenación de cadenas
      BinOp.ExpTypeDef := TYPE_STRING;
    end else begin
      GenError('Se esperaba una cadena', BinOp.Right.SrcPos);
      BinOp.ExpTypeDef := TYPE_STRING;
    end;
    Exit;
  end;
  case BinOp.Op of
    '+', '-': begin
      if not LeftType.IsNumeric then
        Warning('Operador aritmético con tipo no numérico', BinOp.Left.SrcPos);
      if not RightType.IsNumeric then
        Warning('Operador aritmético con tipo no numérico', BinOp.Right.SrcPos);
      //Asignamos tipo de la expresión.
      {*** Por ahora asumimos el Tipo INTEGER pero el análisis debe ser más complicado.
      Se ha planeado asignar métodos (con operadores) a los tipos básicos, de modo que una
      oepración como "a + b", se traduzca a "a._add(b)". }
      if (LeftType = TYPE_REAL) or (RightType=TYPE_REAL) then begin
        //Alguno de los sumandos es en coma flotante
        BinOp.ExpTypeDef := TYPE_REAL;
      end else if (LeftType = TYPE_BYTE) and (RightType=TYPE_BYTE) then begin
        //Los dos son bytes, Optimizamos el tipo.
        BinOp.ExpTypeDef := TYPE_BYTE;
      end else begin
        BinOp.ExpTypeDef := TYPE_INTEG;
      end;
    end;
    '*', 'div', 'mod': begin
      if not LeftType.IsNumeric then
        Warning('Operador aritmético con tipo no numérico', BinOp.Left.SrcPos);
      if not RightType.IsNumeric then
        Warning('Operador aritmético con tipo no numérico', BinOp.Right.SrcPos);
      BinOp.ExpTypeDef := TYPE_INTEG;
    end;
    '/': begin
      if not LeftType.IsNumeric then
        Warning('Operador aritmético con tipo no numérico', BinOp.Left.SrcPos);
      if not RightType.IsNumeric then
        Warning('Operador aritmético con tipo no numérico', BinOp.Right.SrcPos);
      BinOp.ExpTypeDef := TYPE_REAL;
    end;
    'and', 'or', 'not': begin
      // Verificar tipos booleanos
      BinOp.ExpTypeDef := TYPE_BOOL;
    end;
    '=', '<>', '<', '>', '<=', '>=': begin
      // Verificar compatibilidad
      if (LeftType <> nil) and (RightType <> nil) then begin
        if not AreTypesCompatible(LeftType, RightType) then
          Warning('Comparación de tipos incompatibles', BinOp.SrcPos);
      end;
      BinOp.ExpTypeDef := TYPE_BOOL;
    end;
  end;
end;
procedure TSemanticAnalyzer.VisitUnaryOp(UnaryOp: TUnaryOp);
var
  OpType: TTypeDef;
begin
  VisitNode(UnaryOp.Operand);
  OpType := UnaryOp.Operand.ExpTypeDef;
  if OpType = Nil then begin
    GenError('No se puede determinar el tipo de la operación.', UnaryOp.SrcPos);
    Exit;
  end;
  case UnaryOp.Op of
    '+', '-': begin
      if not OpType.IsNumeric then
        Warning('Operador unario con tipo no numérico', UnaryOp.Operand.SrcPos);
      UnaryOp.ExpTypeDef := TYPE_INTEG;
    end;
    'not': begin
      if (OpType <> nil) and (OpType.TypeName <> 'BOOLEAN') then
        Warning('NOT aplicado a tipo no booleano', UnaryOp.Operand.SrcPos);
      UnaryOp.ExpTypeDef := TYPE_BOOL;
    end;
  end;
end;
procedure TSemanticAnalyzer.VisitProcFunctCall(ProcFuncCall: TProcFunctCall);
{Visita la llamada a un procedimiento o función, que se ha identificado como tal en el
análisis sintáctico.}
var
  Sym: TSymbol;
  i: Integer;
  Param: TVarDecl;
  Parent: TASTNode;
  FuncRef: TIdentifierRef;
  Argument: TExpression;
  ArgType: TTypeDef;
begin
  //Visitar primero la expresión base.
  VisitNode(ProcFuncCall.ProcFunRef);
  if ProcFuncCall.ProcFunRef.NodeType = ntIdentifierRef then begin
    //Caso normal: hay un identificador.
    FuncRef := TIdentifierRef(ProcFuncCall.ProcFunRef);
    //Buscar el procedimiento/función.
    Sym := FCurrentScope.LookupRecursive(FuncRef.Name);
    if Sym = nil then begin
      GenError('Identificador no declarado: ' + FuncRef.Name, ProcFuncCall.SrcPos);
      Exit;
    end;
    if (Sym.Kind <> skFunction) and (Sym.Kind <> skProcedure) then begin
      GenError(FuncRef.Name + ' no es una función o procedimiento', ProcFuncCall.SrcPos);
      Exit;
    end;
    //Completa atributos
    ProcFuncCall.IsProcedure := (Sym.Kind = skProcedure);   //Aquí se puede saber si es proc. o función.
    ProcFuncCall.IsIntrinsic := Sym.IsIntrinsic;            //Y si es del sistema.
    //Valida el uso de los procedimiento o actualiza el tipo de retorno de las funciones.
    if ProcFuncCall.IsProcedure then begin
      //Verificar que se use en una sentencia y no en una expresión.
      Parent := ProcFuncCall.Parent;
      if Parent = Nil then
        //No se identifica al padre
      else if Parent.NodeType = ntBlock then
        // OK: está en una sentencia
      else begin
        GenError('El procedimiento ' + FuncRef.Name + ' no puede usarse como expresión',
              ProcFuncCall.SrcPos);
      end;
    end else begin
      //Es una función. Actualiza el tipo que devuelve.
      ProcFuncCall.ExpTypeDef := Sym.ReturnType;   //Puede cambiar en funciones del sistema.
    end;
    //Verifica argumentos
    if Sym.IsIntrinsic then begin
      //Verificación flexible: aceptan cualquier número de argumentos
      //y cualquier tipo (dentro de lo razonable)
      for i := 0 to ProcFuncCall.Arguments.Count - 1 do begin
        VisitNode(ProcFuncCall.Arguments[i]);
        // No verificamos tipos estrictos
      end;
      //Validaciones específicas de las funciones del sistema.
      if Sym = SYS_LENGTH then begin
        //Caso especial. Se puede optimizar.
        if ProcFuncCall.Arguments.Count <> 1 then begin
          GenError('LENGTH espera exactamente un argumento', ProcFuncCall.SrcPos);
          Exit;
        end;
        Argument := ProcFuncCall.Arguments[0];
        //Length() puede devolver un BYTE o INTEGER dependiendo del argumento.
        ProcFuncCall.ExpTypeDef := GetLengthType(Argument);  //Puede generar error.
      end else if Sym = SYS_SETLENGTH then begin
        //Verificar número de argumentos
        if ProcFuncCall.Arguments.Count <> 2 then begin
          GenError('SETLENGTH espera exactamente 2 argumentos', ProcFuncCall.SrcPos);
          Exit;
        end;
        {No se implementará SETLENGTH por ahora puesto que la CPU6502 es limitada para la
        gestión de memoria dinámica.}
      end else if Sym = SYS_CHR then begin
        if ProcFuncCall.Arguments.Count <> 1 then begin
          GenError('CHR espera exactamente un argumento', ProcFuncCall.SrcPos);
          Exit;
        end;
        ArgType := ProcFuncCall.Arguments[0].ExpTypeDef;
        if (ArgType = nil) or (not ArgType.GetFinalDef.IsOrdinal) then
          GenError('CHR espera un argumento ordinal', ProcFuncCall.Arguments[0].SrcPos);
      end else if Sym = SYS_SQRT then begin
        if ProcFuncCall.Arguments.Count <> 1 then begin
          GenError('SQRT espera exactamente un argumento', ProcFuncCall.SrcPos);
          Exit;
        end;
        ArgType := ProcFuncCall.Arguments[0].ExpTypeDef;
        if (ArgType = nil) or (not ArgType.GetFinalDef.IsNumeric) then
          GenError('SQRT espera un argumento numérico', ProcFuncCall.Arguments[0].SrcPos);
      end else if Sym = SYS_ABS then begin
        if ProcFuncCall.Arguments.Count <> 1 then begin
          GenError('ABS espera exactamente un argumento', ProcFuncCall.SrcPos);
          Exit;
        end;
        ArgType := ProcFuncCall.Arguments[0].ExpTypeDef;
        if (ArgType = nil) or (not ArgType.GetFinalDef.IsNumeric) then
          GenError('ABS espera un argumento numérico', ProcFuncCall.Arguments[0].SrcPos);
        //El tipo de retorno es el mismo que el del argumento
        ProcFuncCall.ExpTypeDef := ArgType;
      end;
    end else begin  //Proc./Funciones normales
      //Enlaza referencia a la declaración, si existe.
      if Sym.Declaration.NodeType = ntProcFunctDecl then begin
        //Su declaración figura como procedimiento o función
        ProcFuncCall.Declaration := TProcFunctDecl(Sym.Declaration); //Enlaza a declaración
      end else begin  //Figura como otra cosa
        GenError('Declaración inválida para: ' + FuncRef.Name, ProcFuncCall.SrcPos);
        Exit;
      end;
      //Valida parámetros
      if Sym.Parameters <> nil then begin
        if ProcFuncCall.Arguments.Count <> Sym.Parameters.Count then
          GenError('Número incorrecto de argumentos para ' + FuncRef.Name + ' (esperaba ' +
                IntToStr(Sym.Parameters.Count) + ', tiene ' +
                IntToStr(ProcFuncCall.Arguments.Count) + ')', ProcFuncCall.SrcPos);

        //Verifica tipos de argumentos
        for i := 0 to Min(ProcFuncCall.Arguments.Count, Sym.Parameters.Count) - 1 do begin
          VisitNode(ProcFuncCall.Arguments[i]);
          ArgType := GetTypeOf(ProcFuncCall.Arguments[i]);
          Param := TVarDecl(Sym.Parameters[i]);
          ResolveTypeDef(Param.TypeDef);   //*** ¿Es necesario? ¿No sería VisitNode()?
          if not AreTypesCompatible(Param.TypeDef, ArgType) then begin
            GenError('Tipo de argumento incompatible para parámetro ' + IntToStr(i+1) + ' de ' +
                  FuncRef.Name, ProcFuncCall.Arguments[i].SrcPos);
          end;
        end;
      end else begin
        //Sin parámetros declarados, verifica que no haya argumentos
        if ProcFuncCall.Arguments.Count > 0 then
          GenError(FuncRef.Name + ' no acepta argumentos', ProcFuncCall.SrcPos);
      end;
    end;
  end else begin
    //Es una expresión compleja: obj.metodo(arg), arr[i](arg), etc.
    //Verificar que el tipo de ProcFunRef sea procedural
    if (ProcFuncCall.ProcFunRef.ExpTypeDef = nil) or
       (ProcFuncCall.ProcFunRef.ExpTypeDef.GetFinalDef.NodeType <> ntProcedTypeDef) then begin
         GenError('La expresión no es de tipo procedural', ProcFuncCall.SrcPos);
    end;
    //Quedan pendientes las validaciones adicionales.
    //...
  end;
end;
procedure TSemanticAnalyzer.VisitFieldAccess(FieldAccess: TFieldAccess);
  function FindFieldInRecord(RecordType: TRecordTypeDef; const FieldName: string): TVarDecl;
  {Busca un campo por su nombre en un TRecordTypeDef, considerando:
    - Los campos no variantes (RecordType.Fields).
    - El campo selector (RecordType.VarSelector).
    - Los campos de cada rama variante (RecordType.Branches[i].Fields).
    Devuelve el TVarDecl del campo, o NIL si no se encuentra.}
  var
    i, j: Integer;
    Field: TASTNode;
    Branch: TVariantBranch;
    FieldDecl: TVarDecl;
  begin
    Result := nil;
    //Busca en los campos no variantes
    for Field in RecordType.Fields do begin
      if Field.NodeType = ntVarDecl then begin
        FieldDecl := TVarDecl(Field);
        if CompareText(FieldDecl.Name, FieldName) = 0 then
          Exit(FieldDecl);
      end;
    end;
    //Busca en el campo selector
    if (RecordType.VarSelector <> nil) and
       (CompareText(RecordType.VarSelector.Name, FieldName) = 0) then
      Exit(RecordType.VarSelector);
    //Busca en los campos de cada rama variante
    if RecordType.Branches <> nil then begin
      for i := 0 to RecordType.Branches.Count - 1 do begin
        Branch := RecordType.Branches[i];
        for Field in Branch.Fields do begin
          if Field.NodeType = ntVarDecl then begin
            FieldDecl := TVarDecl(Field);
            if CompareText(FieldDecl.Name, FieldName) = 0 then
              Exit(FieldDecl);
          end;
        end;
      end;
    end;
  end;
var
  RecordVarType: TTypeDef;
  FieldDecl: TVarDecl;
  RecordTypeDef: TRecordTypeDef;
begin
  //Analiza la variable registro y resuelve tipos
  VisitNode(FieldAccess.RecordVar);
  RecordVarType := FieldAccess.RecordVar.ExpTypeDef;
  if RecordVarType = nil then begin
    GenError('No se puede determinar el tipo del registro', FieldAccess.RecordVar.SrcPos);
    Exit;
  end;
  //"RecordVarType" puede ser un alias (como "MiRecord") en lugar del RECORD.
  RecordVarType := RecordVarType.GetFinalDef;   //La definición final, debe ser un RECORD.
  if RecordVarType = Nil then begin
    //No se ha encontrado la definición del RECORD.
    //Error('No se tiene información del registro.', FieldAccess.SrcPos);  *** Para no saturar de mensajes
    Exit;
  end;
  //Verifica que sea un RECORD
  if RecordVarType.NodeType <> ntRecordTypeDef then begin
    GenError('El acceso a campo solo es válido para RECORDs', FieldAccess.SrcPos);
    Exit;
  end;
  RecordTypeDef := TRecordTypeDef(RecordVarType);
  //Busca el campo en el registro
  FieldDecl := FindFieldInRecord(RecordTypeDef, FieldAccess.FieldName);
  if FieldDecl <> nil then begin
    FieldAccess.ExpTypeDef := FieldDecl.TypeDef;
  end else begin
    GenError('Campo no encontrado en el RECORD: ' + FieldAccess.FieldName, FieldAccess.SrcPos);
  end;
end;
procedure TSemanticAnalyzer.VisitPointerDeref(PointerDeref: TPointerDeref);
var
  PtrType: TTypeDef;
  PointerTypeDef: TPointerTypeDef;
begin
  VisitNode(PointerDeref.PointerVar);
  PtrType := PointerDeref.PointerVar.ExpTypeDef;
  if PtrType <> nil then begin
    PtrType := PtrType.GetFinalDef;   //Por si es un alias a puntero
    if not (PtrType.NodeType = ntPointerTypeDef) then begin
      GenError('^ solo puede aplicarse a punteros', PointerDeref.SrcPos);
    end;
    PointerTypeDef := TPointerTypeDef(PtrType);
    PointerDeref.ExpTypeDef := PointerTypeDef.TargetTypeDef;
  end;
end;
procedure TSemanticAnalyzer.VisitArrayRef(ArrayRef: TArrayRef);
var
  ArrayVarType, IdxType: TTypeDef;
  index: TExpression;
begin
  //Analiza el nodo de la variable arreglo.
  VisitNode(ArrayRef.ArrayVar);
  //Determina el tipo del arreglo base
  ArrayVarType := ArrayRef.ArrayVar.ExpTypeDef;
  if ArrayVarType = Nil then begin
    GenError('No se puede determinar el tipo del arreglo', ArrayRef.ArrayVar.SrcPos);
    Exit;
  end;
  ArrayVarType := ArrayVarType.GetFinalDef;   //Por si es un alias del arreglo.
  if ArrayVarType = Nil then begin
    GenError('No se puede determinar el tipo del arreglo', ArrayRef.ArrayVar.SrcPos);
    Exit;
  end;
  //Verificar que sea un arreglo
  if ArrayVarType.NodeType = ntArrayTypeDef then begin
    //Actualiza el tipo de la expresión, para que no tenga que buscarse de nuevo.
    ArrayRef.ExpTypeDef := TArrayTypeDef(ArrayVarType).ElemTypeDef;
    //Verifica número de índices
    if ArrayRef.Indices.Count <> TArrayTypeDef(ArrayVarType).ArrayIndexes.Count then begin
      GenError('Número incorrecto de índices para el arreglo (esperaba ' +
            IntToStr(TArrayTypeDef(ArrayVarType).ArrayIndexes.Count) + ', tiene ' +
            IntToStr(ArrayRef.Indices.Count) + ')', ArrayRef.SrcPos);
      Exit;
    end;
    //Analiza índices
    for index in ArrayRef.Indices do begin
      VisitNode(index);
      IdxType := index.ExpTypeDef;
      if IdxType = Nil then begin
        GenError('No se puede determinar el tipo del índice.', ArrayRef.SrcPos);
        Continue;
      end;
      if not IdxType.IsOrdinal then begin
        Warning('El índice debe ser de tipo ordinal', index.SrcPos);
      end;
    end;
  end else if ArrayVarType = TYPE_STRING then begin
    //Una cadena es un arreglo de char
    ArrayRef.ExpTypeDef := TYPE_CHAR;
    //Verifica número de índices
    if ArrayRef.Indices.Count <> 1 then begin
      GenError('Se esperaba un índice.', ArrayRef.SrcPos);
      Exit;
    end;
    //Analiza índice
    index := ArrayRef.Indices[0];
    VisitNode(index);
    IdxType := index.ExpTypeDef;
    if IdxType = Nil then begin
      GenError('No se puede determinar el tipo del índice.', ArrayRef.SrcPos);
      Exit;
    end;
    if not IdxType.GetFinalDef.IsOrdinal then begin
      GenError('El índice debe ser de tipo ordinal.', index.SrcPos);
      Exit;
    end;
    if IdxType.GetFinalDef <> TYPE_BYTE then begin
      Warning('El índice de una cadena se truncará a Byte', index.SrcPos);
    end;
  end else begin
    GenError('[] solo puede aplicarse a arreglos', ArrayRef.SrcPos);
    Exit;
  end;
end;
{$endregion}
{$region "Visitantes de sentencias"}
procedure TSemanticAnalyzer.VisitAssignment(Assign: TAssignment);
var
  TargetType, ValueType: TTypeDef;
begin
  //Analiza destino
  VisitNode(Assign.Target);
  TargetType := Assign.Target.ExpTypeDef;

  //Analiza valor
  VisitNode(Assign.Value);
  ValueType := Assign.Value.ExpTypeDef;

  // Verificar compatibilidad
  if TargetType = nil then
    GenError('No se puede determinar el tipo del destino', Assign.Target.SrcPos)
  else if ValueType = nil then
    GenError('No se puede determinar el tipo del valor', Assign.Value.SrcPos)
  else if not AreTypesCompatible(TargetType, ValueType) then
    GenError('Tipos incompatibles en la asignación', Assign.SrcPos);
end;
procedure TSemanticAnalyzer.VisitIfStatement(IfStmt: TIfStatement);
var
  CondType: TTypeDef;
begin
  // Analizar condición
  VisitNode(IfStmt.Condition);
  CondType := IfStmt.Condition.ExpTypeDef;
  if CondType = nil then
    GenError('No se puede determinar el tipo de la condición', IfStmt.Condition.SrcPos)
  else if (CondType.GetFinalDef<>TYPE_BOOL) then
    Warning('La condición debería ser booleana', IfStmt.Condition.SrcPos);

  // Analizar ramas
  if IfStmt.ThenBranch <> nil then
    VisitBlock(IfStmt.ThenBranch);
  if IfStmt.ElseBranch <> nil then
    VisitBlock(IfStmt.ElseBranch);
end;
procedure TSemanticAnalyzer.VisitWhileLoop(WhileLoop: TWhileLoop);
begin
  VisitNode(WhileLoop.Condition);
  if WhileLoop.Body <> nil then
    VisitBlock(WhileLoop.Body);
end;
procedure TSemanticAnalyzer.VisitRepeatUntil(RepeatUntil: TRepeatUntil);
begin
  if RepeatUntil.Body <> nil then
    VisitBlock(RepeatUntil.Body);
  VisitNode(RepeatUntil.Condition);
end;
procedure TSemanticAnalyzer.VisitForLoop(ForLoop: TForLoop);
var
  Sym: TSymbol;
begin
  //Verificar la variable de control
  if ForLoop.ControlVar <> nil then begin
    Sym := FCurrentScope.LookupRecursive(ForLoop.ControlVar.Name);
    if Sym = nil then begin
      GenError('Variable de control no declarada: ' + ForLoop.ControlVar.Name, ForLoop.ControlVar.SrcPos)
    end else begin
      if not Sym.TypeDef.GetFinalDef.IsOrdinal then
        GenError('La variable de control debe ser de tipo ordinal', ForLoop.ControlVar.SrcPos);
    end;
  end;

  //Analiza expresiones
  VisitNode(ForLoop.StartExpr);
  VisitNode(ForLoop.EndExpr);

  //Analiza cuerpo
  if ForLoop.Body <> nil then
    VisitBlock(ForLoop.Body);
end;
procedure TSemanticAnalyzer.VisitCaseStatement(CaseStmt: TCaseStatement);
var
  i: Integer;
  SelectorType: TTypeDef;
begin
  // Analizar selector
  VisitNode(CaseStmt.Selector);
  SelectorType := GetTypeOf(CaseStmt.Selector);
  if SelectorType = nil then
    GenError('No se puede determinar el tipo del selector', CaseStmt.Selector.SrcPos);

  // Analizar ramas
  for i := 0 to CaseStmt.Branches.Count - 1 do
    VisitCaseBranch(CaseStmt.Branches[i]);

  // Analizar ELSE
  if CaseStmt.ElseBranch <> nil then
    VisitBlock(CaseStmt.ElseBranch);
end;
procedure TSemanticAnalyzer.VisitCaseBranch(CaseBranch: TCaseBranch);
var
  i: Integer;
begin
  // Analizar constantes
  for i := 0 to CaseBranch.Constants.Count - 1 do
    VisitNode(CaseBranch.Constants[i]);

  // Analizar instrucción
  if CaseBranch.Statement <> nil then
    VisitBlock(CaseBranch.Statement);
end;
procedure TSemanticAnalyzer.VisitWithStatement(WithStmt: TWithStatement);
var
  RecordType: TTypeDef;
begin
  // Analizar la expresión del WITH
  VisitNode(WithStmt.RecordVar);
  RecordType := GetTypeOf(WithStmt.RecordVar);

  // Verificar que sea un registro
  if RecordType = nil then
    GenError('WITH requiere una expresión de tipo RECORD', WithStmt.RecordVar.SrcPos)
  else if not (RecordType.NodeType = ntRecordTypeDef) then
    GenError('WITH solo puede usarse con RECORDs', WithStmt.RecordVar.SrcPos);

  // Entrar en el ámbito del WITH
  EnterWithScope(WithStmt.RecordVar);
  try
    // Analizar el cuerpo
    if WithStmt.Body <> nil then
      VisitBlock(WithStmt.Body);
  finally
    ExitWithScope;
  end;
end;
procedure TSemanticAnalyzer.VisitExitStatement(ExitStmt: TExitStatement);
var
  ReturnType: TTypeDef;
  ValueType: TTypeDef;
  Func: TProcFunctDecl;
begin
  if ExitStmt.HasReturnValue then begin
    //Verificamos que estamos en una función
    if not IsInFunction then begin
      GenError('EXIT con valor solo permitido en funciones', ExitStmt.SrcPos);
      Exit;
    end;
    //Verificamos compatibilidad del valor de retorno
    VisitNode(ExitStmt.ReturnValue);
    ValueType := GetTypeOf(ExitStmt.ReturnValue);
    Func := GetCurrentFunction;
    if Func <> nil then begin
      ReturnType := Func.ReturnTypeDef;
      if ReturnType = nil then
        GenError('No se puede determinar el tipo de retorno de la función', ExitStmt.SrcPos)
      else if not AreTypesCompatible(ReturnType, ValueType) then
        GenError('Tipo de retorno incompatible en EXIT', ExitStmt.SrcPos);
    end;
  end
  else
  begin
    // EXIT sin valor: permitido en procedimientos y funciones
    // En funciones, genera advertencia
    if IsInFunction then
      Warning('EXIT sin valor en función', ExitStmt.SrcPos);
  end;
end;
{$endregion}
{$region "Visitantes de nodos principales}
procedure TSemanticAnalyzer.VisitNode(Node: TASTNode);
begin
  if Node = nil then Exit;

  case Node.NodeType of
    //Programas y unidades
    ntProgram       : VisitProgram(TProgram(Node));
    ntUnit          : VisitUnit(TUnit(Node));
    //Bloques y declaraciones
    ntBlock         : VisitBlock(TBlock(Node));
    ntVarDecl       : VisitVarDecl(TVarDecl(Node));
    ntConstDecl     : VisitConstDecl(TConstDecl(Node));
    ntProcFunctDecl : VisitProcFunctDecl(TProcFunctDecl(Node));
    ntTypeDecl      : VisitTypeDecl(TTypeDecl(Node));
    //Definiciones de tipos
    ntSimpleTypeDef : ;
    ntSubranTypeDef : VisitSubrangeTypeDef(TSubranTypeDef(Node));
    ntEnumTypeDef   : VisitEnumTypeDef(TEnumTypeDef(Node));
    ntArrayTypeDef  : VisitArrayTypeDef(TArrayTypeDef(Node));
    ntRecordTypeDef : VisitRecordTypeDef(TRecordTypeDef(Node));
    ntPointerTypeDef: VisitPointerTypeDef(TPointerTypeDef(Node));
    ntSetTypeDef    : VisitSetTypeDef(TSetTypeDef(Node));
    ntAliasTypeDef  : VisitAliasTypeDef(TAliasTypeDef(Node));
    ntProcedTypeDef : ;  //*** Falta implementar
    //Sentencias
    ntAssignment    : VisitAssignment(TAssignment(Node));
    ntIfStatement   : VisitIfStatement(TIfStatement(Node));
    ntWhileLoop     : VisitWhileLoop(TWhileLoop(Node));
    ntRepeatUntil   : VisitRepeatUntil(TRepeatUntil(Node));
    ntForLoop       : VisitForLoop(TForLoop(Node));
    ntCaseStatement : VisitCaseStatement(TCaseStatement(Node));
    ntCaseBranch    : VisitCaseBranch(TCaseBranch(Node));
    ntWithStatement : VisitWithStatement(TWithStatement(Node));
    ntExitStatement : VisitExitStatement(TExitStatement(Node));
    //Expresiones
    ntNumberLiteral : VisitNumberLiteral(TNumberLiteral(Node));
    ntBooleanLiteral: VisitBooleanLiteral(TBooleanLiteral(Node));
    ntStringLiteral : VisitStringLiteral(TStringLiteral(Node));
    ntArrayLiteral  : VisitArrayLiteral(TArrayLiteral(Node));
    ntRecordLiteral : VisitRecordLiteral(TRecordLiteral(Node));
    ntPointerLiteral: VisitPointerLiteral(TPointerLiteral(Node));
    ntSetLiteral    : VisitSetLiteral(TSetLiteral(Node))  ;
    ntIdentifierRef : VisitIdentifierRef(TIdentifierRef(Node));
    ntBinaryOp      : VisitBinaryOp(TBinaryOp(Node));
    ntUnaryOp       : VisitUnaryOp(TUnaryOp(Node));
    ntProcFunctCall : VisitProcFunctCall(TProcFunctCall(Node));
    ntFieldAccess   : VisitFieldAccess(TFieldAccess(Node));
    ntPointerDeref  : VisitPointerDeref(TPointerDeref(Node));
    ntArrayRef      : VisitArrayRef(TArrayRef(Node));
  end;
end;
procedure TSemanticAnalyzer.VisitBlock(Block: TBlock);
var
  i: Integer;
begin
  if Block = nil then Exit;
  EnterScope;
  try
    for i := 0 to Block.Statements.Count - 1 do
      VisitNode(Block.Statements[i]);
  finally
    ExitScope;
  end;
end;
procedure TSemanticAnalyzer.VisitProgram(Prog: TProgram);
var
  Node: TASTNode;
begin
  if Prog = nil then Exit;
  //Registra primero las declaraciones globales
  RegisterDeclarations(Prog.Declarations);

  {Analizar primero las declaraciones de tipos y variables para registrar sus símbolos
  (como los valores de los enumerados).}
  for Node in Prog.Declarations do begin
    if Node.NodeType in [ntTypeDecl, ntVarDecl, ntConstDecl] then begin
        VisitNode(Node);
    end;
  end;

  //Analizar los cuerpos de los procedimientos/funciones
  for Node in Prog.Declarations do begin
    if Node.NodeType = ntProcFunctDecl then begin
      if not TProcFunctDecl(Node).IsForward then
        VisitProcFunctDecl(TProcFunctDecl(Node));
    end;
  end;
  CheckForwardDeclarations;
  //Analiza el cuerpo principal
  VisitBlock(Prog.Body);
end;
procedure TSemanticAnalyzer.VisitUnit(Unit0: TUnit);
var
  Node: TASTNode;
begin
  if Unit0 = nil then Exit;
  FCurrentUnit := Unit0;
  //Registrar declaraciones de interface
  RegisterDeclarations(Unit0.InterfaceDecls);
  //Registrar declaraciones de implementation
  RegisterDeclarations(Unit0.ImplementationDecls);
  //Analizar cuerpos de procedimientos/funciones en IMPLEMENTATION
  for Node in Unit0.ImplementationDecls do begin
    if Node.NodeType = ntProcFunctDecl then begin
      if not TProcFunctDecl(Node).IsForward then
        VisitProcFunctDecl(TProcFunctDecl(Node));
    end;
  end;
  // Analizar initialization y finalization
  if Unit0.InitializationBlock <> nil then
    VisitBlock(Unit0.InitializationBlock);
  if Unit0.FinalizationBlock <> nil then
    VisitBlock(Unit0.FinalizationBlock);
end;
{$endregion}
{$region "Análisis e Inicialización"}
function TSemanticAnalyzer.Analyze(Prog: TProgram): Boolean;
begin
  Reset;
  RegisterBuiltinTypes;
  RegisterIntrinsicProcedures;
  VisitProgram(Prog);
  Result := FErrors = 0;
end;
function TSemanticAnalyzer.Analyze(Unit0: TUnit): Boolean;
begin
  Reset;
  RegisterBuiltinTypes;
  RegisterIntrinsicProcedures;
  VisitUnit(Unit0);
  Result := FErrors = 0;
end;
procedure TSemanticAnalyzer.Reset;
begin
  FGlobalScope.Clear;
  FCurrentScope := FGlobalScope;
  FErrors := 0;
  FWarnings := 0;
  FCurrentProcedure := nil;
  FCurrentUnit := nil;
  FInWith := False;
  FWithScope := nil;
  SYS_LENGTH := nil;
  SYS_INTTOSTR := nil;
  SYS_FLOATTOSTR := nil;
  SYS_BOOLTOSTR := nil;
  SYS_STRTOINT := nil;
  SYS_STRTOFLOAT := nil;
  SYS_STRTOBOOL := nil;
  SYS_CHR := nil;
  SYS_SQRT := nil;
  SYS_ABS := nil;
end;
procedure TSemanticAnalyzer.RegisterBuiltinTypes;
var
  SrcPos: TSrcPos;
  Sym: TSymbol;
begin
  SrcPos.idCtx := 0;
  SrcPos.row := 0;
  SrcPos.col := 0;

  //Tipos predefinidos
  Sym := TSymbol.Create('BYTE', skType);
  Sym.TypeDef := TSimpleTypeDef.Create('BYTE', True, True);
  Sym.TypeDefOwner := True;  //Para que se libere aquí ya que el AST no lo hará.
  FGlobalScope.Declare(Sym);
  TYPE_BYTE := TSimpleTypeDef(Sym.TypeDef);

  Sym := TSymbol.Create('WORD', skType);
  Sym.TypeDef := TSimpleTypeDef.Create('WORD',True, True);
  Sym.TypeDefOwner := True;  //Para que se libere aquí ya que el AST no lo hará.
  FGlobalScope.Declare(Sym);
  TYPE_WORD := TSimpleTypeDef(Sym.TypeDef);

  Sym := TSymbol.Create('INTEGER', skType);
  Sym.TypeDef := TSimpleTypeDef.Create('INTEGER', True, True);
  Sym.TypeDefOwner := True;  //Para que se libere aquí ya que el AST no lo hará.
  FGlobalScope.Declare(Sym);
  TYPE_INTEG := TSimpleTypeDef(Sym.TypeDef);

  Sym := TSymbol.Create('REAL', skType);
  Sym.TypeDef := TSimpleTypeDef.Create('REAL', True, False);
  Sym.TypeDefOwner := True;  //Para que se libere aquí ya que el AST no lo hará.
  FGlobalScope.Declare(Sym);
  TYPE_REAL := TSimpleTypeDef(Sym.TypeDef);

  Sym := TSymbol.Create('BOOLEAN', skType);
  Sym.TypeDef := TSimpleTypeDef.Create('BOOLEAN', False, True);
  Sym.TypeDefOwner := True;  //Para que se libere aquí ya que el AST no lo hará.
  FGlobalScope.Declare(Sym);
  TYPE_BOOL := TSimpleTypeDef(Sym.TypeDef);

  Sym := TSymbol.Create('CHAR', skType);
  Sym.TypeDef := TSimpleTypeDef.Create('CHAR', False, True);
  Sym.TypeDefOwner := True;  //Para que se libere aquí ya que el AST no lo hará.
  FGlobalScope.Declare(Sym);
  TYPE_CHAR := TSimpleTypeDef(Sym.TypeDef);

  Sym := TSymbol.Create('STRING', skType);
  Sym.TypeDef := TSimpleTypeDef.Create('STRING', False, False);
  Sym.TypeDefOwner := True;  //Para que se libere aquí ya que el AST no lo hará.
  FGlobalScope.Declare(Sym);
  TYPE_STRING := TSimpleTypeDef(Sym.TypeDef);

  Sym := TSymbol.Create('POINTER', skType);
  Sym.TypeDef := TSimpleTypeDef.Create('POINTER', False, False);
  Sym.TypeDefOwner := True;  //Para que se libere aquí ya que el AST no lo hará.
  FGlobalScope.Declare(Sym);
  TYPE_POINTR := TSimpleTypeDef(Sym.TypeDef);

  //Tipo especial para literales de conjunto, sin tipo base fijo
  Sym := TSymbol.Create('SET', skType);
  Sym.TypeDef := TSetTypeDef.Create(SrcPos);
  Sym.TypeDef.TypeName := '#SET';   //Solo como referencia
  Sym.TypeDefOwner := True;
  FGlobalScope.Declare(Sym);
  TYPE_SET := TSetTypeDef(Sym.TypeDef);
end;
procedure TSemanticAnalyzer.RegisterIntrinsicProcedures;
{Registra Procedimientos intrínsecos (del sistema) en la tabla de símbolos.}
var
  Sym: TSymbol;
  Param: TVarDecl;
  DummyPos: TSrcPos;
begin
  DummyPos.idCtx := 0;
  DummyPos.row := 0;
  DummyPos.col := 0;
  //---------- WRITE
  Sym := TSymbol.Create('WRITE', skProcedure);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  //Parámetros: argumentos variables (array of const)
  Param := TVarDecl.Create('Args', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('ARRAY_OF_CONST', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);
  //---------- WRITELN
  Sym := TSymbol.Create('WRITELN', skProcedure);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  //Parámetros: argumentos variables (array of const)
  Param := TVarDecl.Create('Args', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('ARRAY_OF_CONST', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);
  //---------- READ
  Sym := TSymbol.Create('READ', skProcedure);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  //Parámetros: argumentos variables (array of const)
  Param := TVarDecl.Create('Args', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('ARRAY_OF_CONST', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);
  //---------- READLN
  Sym := TSymbol.Create('READLN', skProcedure);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  //Parámetros: argumentos variables (array of const)
  Param := TVarDecl.Create('Args', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('ARRAY_OF_CONST', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);
  //---------- NEW
  Sym := TSymbol.Create('NEW', skProcedure);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  //Parámetros: argumentos variables (array of const)
  Param := TVarDecl.Create('Args', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('ARRAY_OF_CONST', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);
  //---------- DISPOSE
  Sym := TSymbol.Create('DISPOSE', skProcedure);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  //Parámetros: argumentos variables (array of const)
  Param := TVarDecl.Create('Args', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('ARRAY_OF_CONST', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);
  //---------- LENGTH
  Sym := TSymbol.Create('LENGTH', skFunction);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  Sym.ReturnType := TYPE_INTEG;    //Puede cambiar a BYTE dependiendo del argumento.
  SYS_LENGTH := Sym;  //Guarda referencia directa.
  //Parámetros: argumentos variables (array of const)
  Param := TVarDecl.Create('Args', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('ARRAY_OF_CONST', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);
  //---------- INTTOSTR (INTEGER → STRING)
  Sym := TSymbol.Create('INTTOSTR', skFunction);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  Sym.ReturnType := TYPE_STRING;
  SYS_INTTOSTR := Sym;
  Param := TVarDecl.Create('Value', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('INTEGER', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);

  //---------- FLOATTOSTR (REAL → STRING)
  Sym := TSymbol.Create('FLOATTOSTR', skFunction);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  Sym.ReturnType := TYPE_STRING;
  SYS_FLOATTOSTR := Sym;
  Param := TVarDecl.Create('Value', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('REAL', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);

  //---------- BOOLTOSTR (BOOLEAN → STRING)
  Sym := TSymbol.Create('BOOLTOSTR', skFunction);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  Sym.ReturnType := TYPE_STRING;
  SYS_BOOLTOSTR := Sym;
  Param := TVarDecl.Create('Value', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('BOOLEAN', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);

  //---------- STRTOINT (STRING → INTEGER)
  Sym := TSymbol.Create('STRTOINT', skFunction);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  Sym.ReturnType := TYPE_INTEG;
  SYS_STRTOINT := Sym;
  Param := TVarDecl.Create('S', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('STRING', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);

  //---------- STRTOFLOAT (STRING → REAL)
  Sym := TSymbol.Create('STRTOFLOAT', skFunction);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  Sym.ReturnType := TYPE_REAL;
  SYS_STRTOFLOAT := Sym;
  Param := TVarDecl.Create('S', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('STRING', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);

  //---------- STRTOBOOL (STRING → BOOLEAN)
  Sym := TSymbol.Create('STRTOBOOL', skFunction);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  Sym.ReturnType := TYPE_BOOL;
  SYS_STRTOBOOL := Sym;
  Param := TVarDecl.Create('S', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('STRING', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);
  //---------- CHR (ordinal → CHAR)
  Sym := TSymbol.Create('CHR', skFunction);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  Sym.ReturnType := TYPE_CHAR;
  SYS_CHR := Sym;
  Param := TVarDecl.Create('Value', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('INTEGER', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);

  //---------- SQRT (numérico → REAL)
  Sym := TSymbol.Create('SQRT', skFunction);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  Sym.ReturnType := TYPE_REAL;
  SYS_SQRT := Sym;
  Param := TVarDecl.Create('Value', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('REAL', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);

  //---------- ABS (numérico → mismo tipo)
  Sym := TSymbol.Create('ABS', skFunction);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  Sym.ReturnType := TYPE_INTEG;   // Tipo por defecto; se ajusta en VisitProcFunctCall
  SYS_ABS := Sym;
  Param := TVarDecl.Create('Value', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('REAL', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);

  //---------- SETLENGTH (var arr: dynamic array; NewLength: integer)
  Sym := TSymbol.Create('SETLENGTH', skProcedure);
  Sym.Declaration := nil;
  Sym.IsIntrinsic := True;
  Sym.Parameters := TASTNodeList.Create(True);
  SYS_SETLENGTH := Sym;
  // Parámetro 1: el arreglo (por referencia)
  Param := TVarDecl.Create('Arr', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('ARRAY_OF_CONST', DummyPos);  // Tipo genérico
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Param.ParamType := ptyVar;   // ← IMPORTANTE: por referencia
  Sym.Parameters.Add(Param);
  // Parámetro 2: el nuevo tamaño
  Param := TVarDecl.Create('NewLength', DummyPos);
  Param.TypeDef := TAliasTypeDef.Create('INTEGER', DummyPos);
  Param.TypeOwner := True;
  Param.IsParameter := True;
  Param.ParamType := ptyNone;   // por valor
  Sym.Parameters.Add(Param);
  FGlobalScope.Declare(Sym);
end;
constructor TSemanticAnalyzer.Create(Amsg: TMessageManager; Alex: TAleLexer);
begin
  msg := Amsg;
  lex := ALex;
  FGlobalScope := TScope.Create;
  //FCurrentScope := FGlobalScope;
  //FErrors := 0;
  //FWarnings := 0;
  //FCurrentProcedure := nil;
  //FCurrentUnit := nil;
  //FInWith := False;
  //FWithScope := nil;
  //FUnitManager := nil;
end;
destructor TSemanticAnalyzer.Destroy;
begin
  FGlobalScope.Free;
  FWithScope.Free;      //Elimina si se ha creado.
  inherited;
end;
{$endregion}
end.
