open TokenTypes

let rec tokenize input =
  let len = String.length input in

  let numre = Re.compile (Re.Perl.re "^(-?[0-9]+)") in
  let boolre = Re.compile (Re.Perl.re "^(true|false)") in
  let stringre = Re.compile (Re.Perl.re "^([a-zA-Z][a-zA-Z0-9]*)") in
  let addre = Re.compile (Re.Perl.re "^\\+") in
  let subre = Re.compile (Re.Perl.re "^\\-") in
  let multre = Re.compile (Re.Perl.re "^\\*") in 
  let divre = Re.compile (Re.Perl.re "^\\/") in 
  let lpre = Re.compile (Re.Perl.re "^\\(") in
  let rpre = Re.compile (Re.Perl.re "^\\)") in 
  let lbre = Re.compile (Re.Perl.re "^\\{") in
  let rbre = Re.compile (Re.Perl.re "^\\}") in
  let eqre = Re.compile (Re.Perl.re "^\\==") in
  let noteqre = Re.compile (Re.Perl.re "^\\!=") in 
  let grteqre = Re.compile (Re.Perl.re "^\\>=") in 
  let lseqre = Re.compile (Re.Perl.re "^\\<=") in
  let assignre = Re.compile (Re.Perl.re "^\\=") in 
  let grtre = Re.compile (Re.Perl.re "^\\>") in 
  let lsre = Re.compile (Re.Perl.re "^\\<") in  
  let orre = Re.compile (Re.Perl.re "^\\|\\|") in 
  let andre = Re.compile (Re.Perl.re "^\\&&") in 
  let notre = Re.compile (Re.Perl.re "^\\!") in 
  let semire = Re.compile (Re.Perl.re "^\\;") in 
  let int_tre = Re.compile (Re.Perl.re "^int") in 
  let bool_tre = Re.compile (Re.Perl.re "^bool") in 
  let printre = Re.compile (Re.Perl.re "^printf") in 
  let mainre = Re.compile (Re.Perl.re "^main") in
  let ifre = Re.compile (Re.Perl.re "^if") in 
  let elsere = Re.compile (Re.Perl.re "^else") in
  let forre = Re.compile (Re.Perl.re "^for") in 
  let fromre = Re.compile (Re.Perl.re "^from") in
  let tore = Re.compile (Re.Perl.re "^to") in 
  let whilere = Re.compile (Re.Perl.re "^while") in 
  let powre = Re.compile (Re.Perl.re "^\\^") in 
  let wsre = Re.compile (Re.Perl.re "^(\\s+)") in


  if input = "" then [EOF]
    else if Re.execp addre input then Tok_Add::(tokenize (String.sub input 1 (len - 1)))
    else if Re.execp subre input then Tok_Sub::(tokenize (String.sub input 1 (len - 1)))
    else if Re.execp multre input then Tok_Mult::(tokenize (String.sub input 1 (len - 1)))
    else if Re.execp divre input then Tok_Div::(tokenize (String.sub input 1 (len - 1)))
    else if Re.execp lpre input then Tok_LParen::(tokenize (String.sub input 1 (len - 1)))
    else if Re.execp rpre input then Tok_RParen::(tokenize (String.sub input 1 (len - 1)))
    else if Re.execp lbre input then Tok_LBrace::(tokenize (String.sub input 1 (len - 1)))
    else if Re.execp rbre input then Tok_RBrace::(tokenize (String.sub input 1 (len - 1)))
    else if Re.execp eqre input then Tok_Equal::(tokenize (String.sub input 2 (len - 2)))
    else if Re.execp noteqre input then Tok_NotEqual::(tokenize (String.sub input 2 (len - 2)))
    else if Re.execp grteqre input then Tok_GreaterEqual::(tokenize (String.sub input 2 (len - 2)))
    else if Re.execp lseqre input then Tok_LessEqual::(tokenize (String.sub input 2 (len - 2)))
    else if Re.execp assignre input then Tok_Assign::(tokenize (String.sub input 1 (len - 1)))
    else if Re.execp grtre input then Tok_Greater::(tokenize (String.sub input 1 (len - 1)))
    else if Re.execp lsre input then Tok_Less::(tokenize (String.sub input 1 (len - 1)))
    else if Re.execp orre input then Tok_Or::(tokenize (String.sub input 2 (len - 2)))
    else if Re.execp andre input then Tok_And::(tokenize (String.sub input 2 (len - 2)))
    else if Re.execp notre input then Tok_Not::(tokenize (String.sub input 1 (len - 1)))
    else if Re.execp semire input then Tok_Semi::(tokenize (String.sub input 1 (len - 1)))
    else if Re.execp printre input then Tok_Print::(tokenize (String.sub input 6 (len - 6)))
    else if Re.execp int_tre input then Tok_Int_Type::(tokenize (String.sub input 3 (len - 3)))
    else if Re.execp bool_tre input then Tok_Bool_Type::(tokenize (String.sub input 4 (len - 4)))
    else if Re.execp mainre input then Tok_Main::(tokenize (String.sub input 4 (len - 4)))
    else if Re.execp ifre input then Tok_If::(tokenize (String.sub input 2 (len - 2)))
    else if Re.execp elsere input then Tok_Else::(tokenize (String.sub input 4 (len - 4)))
    else if Re.execp forre input then Tok_For::(tokenize (String.sub input 3 (len - 3)))
    else if Re.execp fromre input then Tok_From::(tokenize (String.sub input 4 (len - 4)))
    else if Re.execp tore input then Tok_To::(tokenize (String.sub input 2 (len - 2)))
    else if Re.execp whilere input then Tok_While::(tokenize (String.sub input 5 (len - 5)))
    else if Re.execp powre input then Tok_Pow::(tokenize (String.sub input 1 (len - 1)))
    
    else if Re.execp numre input then
    let numgroup = Re.exec numre input in
    let num = Re.Group.get numgroup 1 in
    let numlen = String.length num in
    let numint = int_of_string num in
    Tok_Int(numint)::(tokenize (String.sub input numlen (len - numlen)))

    else if Re.execp boolre input then
    let boolgroup = Re.exec boolre input in 
    let bool = Re.Group.get boolgroup 1 in 
    let boollen = String.length bool in 
    let boolX = bool_of_string bool in
    Tok_Bool(boolX)::(tokenize (String.sub input boollen (len - boollen)))
    
    else if Re.execp stringre input then
    let stringgroup = Re.exec stringre input in 
    let string = Re.Group.get stringgroup 1 in 
    let stringlen = String.length string in 
    Tok_ID(string)::(tokenize (String.sub input stringlen (len - stringlen)))

    else if Re.execp wsre input then 
    let wsgroup = Re.exec wsre input in 
    let ws = Re.Group.get wsgroup 1 in 
    let wslen = String.length ws in
    (tokenize (String.sub input wslen (len - wslen)))

  else
    failwith "lexing error"


