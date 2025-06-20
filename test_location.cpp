#include <iostream>
#include <fstream>
#include <memory>

// 模拟ANTLR的Token和ParserRuleContext
class Token {
public:
    virtual size_t getLine() const = 0;
    virtual size_t getCharPositionInLine() const = 0;
    virtual size_t getStartIndex() const = 0;
    virtual size_t getStopIndex() const = 0;
    virtual std::string getText() const = 0;
    virtual ~Token() = default;
};

class CommonToken : public Token {
private:
    size_t line;
    size_t charPosition;
    size_t startIndex;
    size_t stopIndex;
    std::string text;
    
public:
    CommonToken(size_t l, size_t cp, size_t si, size_t ei, const std::string& t)
        : line(l), charPosition(cp), startIndex(si), stopIndex(ei), text(t) {}
    
    size_t getLine() const override { return line; }
    size_t getCharPositionInLine() const override { return charPosition; }
    size_t getStartIndex() const override { return startIndex; }
    size_t getStopIndex() const override { return stopIndex; }
    std::string getText() const override { return text; }
};

class ParserRuleContext {
protected:
    Token* start;
    Token* stop;
    
public:
    ParserRuleContext(Token* s, Token* e) : start(s), stop(e) {}
    virtual ~ParserRuleContext() = default;
    
    Token* getStart() const { return start; }
    Token* getStop() const { return stop; }
};

// 模拟CallContext
class CallContext : public ParserRuleContext {
private:
    std::string funcName;
    
public:
    CallContext(Token* s, Token* e, const std::string& name) 
        : ParserRuleContext(s, e), funcName(name) {}
    
    std::string getFuncName() const { return funcName; }
};

// 位置信息结构
struct LocationInfo {
    size_t line;
    size_t charPosition;
    size_t startIndex;
    size_t stopIndex;
    std::string text;
};

// 获取位置信息的函数
LocationInfo getLocationInfo(ParserRuleContext* ctx) {
    LocationInfo info = {0, 0, 0, 0, ""};
    
    if (!ctx) return info;
    
    auto* startToken = ctx->getStart();
    auto* stopToken = ctx->getStop();
    
    if (startToken) {
        info.line = startToken->getLine();
        info.charPosition = startToken->getCharPositionInLine();
        info.startIndex = startToken->getStartIndex();
        info.text = startToken->getText();
    }
    
    if (stopToken) {
        info.stopIndex = stopToken->getStopIndex();
    }
    
    return info;
}

int main() {
    // 模拟starttime()调用在第95行，第4列
    auto* startToken = new CommonToken(95, 4, 1000, 1010, "starttime");
    auto* stopToken = new CommonToken(95, 13, 1000, 1010, "starttime()");
    
    CallContext callCtx(startToken, stopToken, "starttime");
    
    auto location = getLocationInfo(&callCtx);
    
    std::cout << "函数调用: " << callCtx.getFuncName() << "()" << std::endl;
    std::cout << "位置: 第" << location.line << "行，第" << location.charPosition << "列" << std::endl;
    std::cout << "文本: " << location.text << std::endl;
    
    delete startToken;
    delete stopToken;
    
    return 0;
} 