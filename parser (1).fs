//
// Parser for SimpleC programs.  This component checks 
// the input program to see if it meets the syntax rules
// of SimpleC.  The parser returns a string denoting
// success or failure. 
//
// Returns: the string "success" if the input program is
// legal, otherwise the string "syntax_error: ..." is
// returned denoting an invalid SimpleC program.
//
// Jesse Martinez
// 658653608
// 
//
// Original author:
//   Prof. Joe Hummel
//   U. of Illinois, Chicago
//   CS 341, Spring 2022
//

namespace compiler

module parser =
    
    //
    // beginswith
    // Helper function to see what string starts with anything in particular
    //
    let private beginswith ( pattern : string ) ( literal : string ) = 
        literal.StartsWith(pattern)
    //----------------------------------------------------------------------------------
    // matchToken
    //
    let private matchToken expected_token tokens =
        //
        // if the next token matches the expected token,  
        // keep parsing by returning the rest of the tokens.
        // Otherwise throw an exception because there's a 
        // syntax error, effectively stopping compilation
        // at the first error.
        //
        let next_token = List.head tokens

        let isMatch = 
            match expected_token with
            | "int_literal" -> beginswith "int_literal" next_token
            | "str_literal" -> beginswith "str_literal" next_token
            | "identifier" -> beginswith "identifier" next_token
            | _ -> expected_token = next_token 

        if isMatch then
            List.tail tokens
        else
            failwith ("expecting " + expected_token + ", but found " + next_token)
    //----------------------------------------------------------------------------------
    // 
    // stmts: 
    // Parses a sequence of one or more statements
    // <stmts> -> <stmt> <morestmts>
    //
    let rec private stmts tokens = 
        let T1 = stmt tokens //parse single statement
        let T2 = morestmts T1 //If there are anymore statements, continue parsing
        T2 //return the tokens
    //----------------------------------------------------------------------------------
    //
    // morestmts
    // Parses additional statements. Uses and because functions are mutually recursive
    // <morestmts> -> <stmt> <morestmts> | EMPTY
    //
    and private morestmts tokens = 
        match tokens with
        | "}"::_ -> tokens //if the token is '}' then its the end of main; return tokens
        | _ -> 
            let T1 = stmt tokens // Parse another statement
            let T2 = morestmts T1 // Recurse more statements
            T2 // Return the tokens
    //----------------------------------------------------------------------------------
    //
    // stmt 
    // Parses a single statement
    // <stmt> -> | <vardecl> | <input> | <output> | <assignment> | <ifstmt>
    //
    and private stmt tokens = 
        match tokens with 
        | ";"::_ -> // handles empty statement
            let T1 = empty tokens
            T1
        | "int"::_ -> // handles variable declaration statement
            let T1 = variableDeclaration tokens
            T1
        | "cin"::_ -> // handles input statement
            let T1 = input tokens // call helper to parse input statements
            T1
        | "cout"::_ -> // handle output statment
            let T1 = output tokens // call helper to parse output statements
            T1
        | tok :: _ when beginswith "identifier" tok -> // handle assignment statement
            let T1 = assignment tokens // call helper to parse assignment variables
            T1
        | "if"::_ -> // handle if-else statements
            let T1 = ifstmt tokens // call helper function to handle if-else
            T1
        | tok::_ -> 
            failwith("expecting statement, but found " + tok)
    //----------------------------------------------------------------------------------
    //
    // empty:
    // Parses an empty statement ';'
    // <empty> -> ;
    // 
    and private empty tokens = 
        let T1 = matchToken ";" tokens //match the semicolon
        T1 //return the tokens
    //----------------------------------------------------------------------------------
    // 
    // variableDeclaration 
    // Parses the varaible declaration line in SimpleC
    // <vardecl> -> int identifier;
    //
    and private variableDeclaration tokens = 
        let T1 = matchToken "int" tokens // match 'int'
        let T2 = matchToken "identifier" T1 // match 'identifier'
        let T3 = matchToken ";" T2 // match ';' for end of statment
        T3
    //----------------------------------------------------------------------------------
    //
    // input
    // Parses the user input line
    // <input> -> cin >> identifier;
    // 
    and private input tokens = 
        let T1 = matchToken "cin" tokens //match 'cin'
        let T2 = matchToken ">>" T1 // match '>>'
        let T3 = matchToken "identifier" T2 // match 'identifier'
        let T4 = matchToken ";" T3 // match ';' for end of statement
        T4
    //----------------------------------------------------------------------------------
    //
    // output:
    // Parses an output statement
    // <output> -> cout << <output-value> ;
    //
    and private output tokens = 
        let T1 = matchToken "cout" tokens // match 'cout'
        let T2 = matchToken "<<" T1 //match '<<'
        let T3 = outputValue T2 // parse what is being printed 
        let T4 = matchToken ";" T3 //match ';' end of statement
        T4 //return tokens
    //----------------------------------------------------------------------------------
    //
    // outputValue:
    // Parses the value being output by cout
    // <output-value> -> <expr-value> | <endl>
    //
    and private outputValue tokens = 
        match tokens with
        | "endl"::_ -> 
            let T1 = matchToken "endl" tokens //match 'endl'
            T1 // return tokens 
        | _ ->
            let T1 = exprValue tokens // parse an epression value
            T1 //return tokens
    //----------------------------------------------------------------------------------
    //
    // exprValue:
    // Parses a literal value
    // <expr-value> -> int_literal | str_literal | true | false
    //
    and private exprValue tokens = 
        let next = List.head tokens // look at next token

        if beginswith "identifier" next || beginswith "int_literal" next || beginswith "str_literal" next ||
           next = "true" || next = "false" then
            let T1 = List.tail tokens // consume the token
            T1
        else
            failwith ("expecting identifier or literal, but found " + next) // Not valid, throw error
    //----------------------------------------------------------------------------------
    //  
    // assignment
    // Parses assignment statements
    // identifier = <expr> ;
    //
    and private assignment tokens = 
        let T1 = matchToken "identifier" tokens
        let T2 = matchToken "=" T1
        let T3 = expr T2 
        let T4 = matchToken ";" T3
        T4
    //----------------------------------------------------------------------------------
    //
    // expr 
    // Parses expressions and/or values and checks for their operators
    // <expr-value> <expr-op> <expr-value>
    // | <expr-value> 
    //
    and private expr tokens = 
        let T1 = exprValue tokens // get the identifier
        match T1 with 
        | operator :: _ when isOperator operator -> // check helper function if there is a valid operator
            let T2 = exprOperator T1 //call expressOperator to call matchToken
            let T3 = exprValue T2 // get the next identifier
            T3
        | _ -> T1 //no operator identified
    //----------------------------------------------------------------------------------
    //
    // exprOperator
    // matches tokens with certain operators, if there's no match, returns error message
    //  + | - | * | / | ^ | < | <=  | > | >= | == | !=
    //
    and private exprOperator tokens = 
        match tokens with
        | "+" :: _ -> matchToken "+" tokens // Match with '+'
        | "-" :: _ -> matchToken "-" tokens // Match with '-'
        | "*" :: _ -> matchToken "*" tokens // Match with '*'
        | "/" :: _ -> matchToken "/" tokens // Match with '/'
        | "^" :: _ -> matchToken "^" tokens // Match with '^'
        | "<" :: _ -> matchToken "<" tokens // Match with '<'
        | "<=" :: _ -> matchToken "<=" tokens // Match with '<='
        | ">" :: _ -> matchToken ">" tokens // Match with '>'
        | ">=" :: _ -> matchToken ">=" tokens // Match with '>='
        | "==" :: _ -> matchToken "==" tokens // Match with '=='
        | "!=" :: _ -> matchToken "!=" tokens // Match with '!='
        | tok::_ -> failwith ("expecting operator, but found " + tok) // Unrecognized token
        | [] -> failwith "unexpected end of input"
    //----------------------------------------------------------------------------------
    // isOperator
    // Helper function that returns true if there is a valid operator, false if otherwise
    //
    and private isOperator tokens = 
        match tokens with
        | "+" | "-" | "*" | "/" | "^" | "<" | "<=" | ">" | ">=" | "==" | "!=" -> true //if its any of these operators, return true 
        | _ -> false //anything else, return false

    //----------------------------------------------------------------------------------
    // ifstmt
    // Parses if-else statements
    // <ifstmt> -> if ( <condition> ) <then-part> <else-part>
    and private ifstmt tokens = 
        let T1 = matchToken "if" tokens
        let T2 = matchToken "(" T1
        let T3 = condition T2
        let T4 = matchToken ")" T3
        let T5 = thenStmt T4
        let T6 = elseStmt T5
        T6
    //----------------------------------------------------------------------------------
    // condition
    // Parses the conditional statement inside the if statement
    // <condition> -> <expr>
    and private condition tokens =
        expr tokens //return the function expr
    //----------------------------------------------------------------------------------
    // thenStmt
    // Parses the statement that comes after 'then'
    // <then-part> -> <stmt>
    //
    and private thenStmt tokens = 
        stmt tokens // parse the single statement 
    //----------------------------------------------------------------------------------
    // elseStmt
    // Parses the else statements
    // <else-part> -> else <stmt> | EMPTY
    and private elseStmt tokens = 
        match tokens with
        | "else" :: _ ->  //if the token is 'else'
            let T1 = matchToken "else" tokens  //match 'else'
            let T2 = stmt T1 // Handle stmt inside of else block
            T2
        | _ -> tokens // anything else just return the tokens 
    //----------------------------------------------------------------------------------
    //
    // simpleC
    // <simpleC> -> void main ( ) { <stmts> } $
    let private simpleC tokens = 
        // 
        // TODO: Start here by filling it in and
        //       creating your other functions!
        //
        let T1 = matchToken "void" tokens //match void keyword
        let T2 = matchToken "main" T1 //match main keyword
        let T3 = matchToken "(" T2 //match '(' 
        let T4 = matchToken ")" T3 // match ')'
        let T5 = matchToken "{" T4 // match '{'
        let T6 = stmts T5 // parse statements 
        let T7 = matchToken "}" T6 // match '}'
        let T8 = matchToken "$" T7 // match '$'
        T8 //return remaining tokens
    //----------------------------------------------------------------------------------
    //
    // parse tokens
    //
    // Given a list of tokens, parses the list and determines
    // if the list represents a valid SimpleC program.  Returns
    // the string "success" if valid, otherwise returns a 
    // string of the form "syntax_error:...".
    //
    let parse tokens = 
        try
        let result = simpleC tokens
        "Success!"
        with 
        | ex -> "syntax_error: " + ex.Message
