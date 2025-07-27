
// Generated from /home/ljcwsl/0-code/compiler/sysy-dev/src/antlr4/SysY.g4 by ANTLR 4.13.2

#pragma once


#include "antlr4-runtime.h"




class  SysYLexer : public antlr4::Lexer {
public:
  enum {
    INT = 1, FLOAT = 2, CONST = 3, VOID = 4, IF = 5, ELSE = 6, WHILE = 7, 
    BREAK = 8, CONTINUE = 9, RETURN = 10, ADD = 11, SUB = 12, MUL = 13, 
    DIV = 14, MOD = 15, EQ = 16, GT = 17, GE = 18, LT = 19, LE = 20, NE = 21, 
    NOT = 22, AND = 23, OR = 24, COMMA = 25, SEMI = 26, LBRACK = 27, RBRACK = 28, 
    ASSIGN = 29, LBRACE = 30, RBRACE = 31, LPAREN = 32, RPAREN = 33, IDENT = 34, 
    ILITERAL = 35, FLITERAL = 36, STRING = 37, WS = 38, LINECOMMENT = 39, 
    BLOCKCOMMENT = 40
  };

  explicit SysYLexer(antlr4::CharStream *input);

  ~SysYLexer() override;


  std::string getGrammarFileName() const override;

  const std::vector<std::string>& getRuleNames() const override;

  const std::vector<std::string>& getChannelNames() const override;

  const std::vector<std::string>& getModeNames() const override;

  const antlr4::dfa::Vocabulary& getVocabulary() const override;

  antlr4::atn::SerializedATNView getSerializedATN() const override;

  const antlr4::atn::ATN& getATN() const override;

  // By default the static state used to implement the lexer is lazily initialized during the first
  // call to the constructor. You can call this function if you wish to initialize the static state
  // ahead of time.
  static void initialize();

private:

  // Individual action functions triggered by action() above.

  // Individual semantic predicate functions triggered by sempred() above.

};

