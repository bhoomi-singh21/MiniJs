#ifndef INTERPRETER_H
#define INTERPRETER_H

#include <string>
#include <vector>
#include <map>
#include <memory>
#include <iostream>
#include <sstream>
#include <cmath>
#include <algorithm>
#include <chrono>
#include <functional>
#include <stdexcept>

enum TokenType {
    TOKEN_LET, TOKEN_CONST, TOKEN_IDENTIFIER, TOKEN_NUMBER, TOKEN_STRING,
    TOKEN_ASSIGN,
    TOKEN_PLUS_ASSIGN, TOKEN_MINUS_ASSIGN, TOKEN_STAR_ASSIGN, TOKEN_SLASH_ASSIGN, TOKEN_MOD_ASSIGN,
    TOKEN_PLUS, TOKEN_MINUS, TOKEN_MOD, TOKEN_STAR, TOKEN_POWER, TOKEN_SLASH,
    TOKEN_INCREMENT, TOKEN_DECREMENT,
    TOKEN_EQUALS, TOKEN_NOT_EQUALS, TOKEN_LT, TOKEN_GT, TOKEN_LTE, TOKEN_GTE,
    TOKEN_AND, TOKEN_OR, TOKEN_NOT,
    TOKEN_IF, TOKEN_ELSE, TOKEN_FOR, TOKEN_WHILE, TOKEN_DO,
    TOKEN_SWITCH, TOKEN_CASE, TOKEN_DEFAULT,
    TOKEN_CONSOLE_LOG,
    TOKEN_FUNCTION, TOKEN_RETURN, TOKEN_NEW, TOKEN_BREAK, TOKEN_CONTINUE,
    TOKEN_ARROW, TOKEN_TRUE, TOKEN_FALSE,
    TOKEN_NULL, TOKEN_UNDEFINED,
    TOKEN_LPAREN, TOKEN_RPAREN,
    TOKEN_LBRACE, TOKEN_RBRACE,
    TOKEN_LBRACKET, TOKEN_RBRACKET,
    TOKEN_SEMICOLON, TOKEN_COMMA, TOKEN_DOT, TOKEN_SPREAD, TOKEN_COLON,
    TOKEN_QUESTION, TOKEN_TYPEOF,
    TOKEN_TEMPLATE_STRING,
    TOKEN_EOF
};

struct Token {
    TokenType type;
    std::string value;
};

class Lexer {
    std::string src;
    size_t pos = 0;
public:
    Lexer(const std::string& source) : src(source) {}
    char advance() { return pos < src.length() ? src[pos++] : '\0'; }
    char peek(int offset = 0) { size_t p = pos + offset; return p < src.length() ? src[p] : '\0'; }
    std::vector<Token> tokenize();
};

struct JSValue {
    enum Type {
        VAL_NUMBER, VAL_STRING, VAL_BOOL, VAL_NULL, VAL_UNDEFINED,
        VAL_ARRAY, VAL_OBJECT, VAL_FUNCTION, VAL_DATE
    } type;

    double numVal = 0;
    std::string strVal;
    bool boolVal = false;
    std::vector<JSValue> arrVal;
    std::map<std::string, JSValue> objVal;

    // Function internals
    std::vector<std::string> params;
    std::string bodySrc;

    JSValue() : type(VAL_UNDEFINED) {}
    JSValue(Type t) : type(t) {}
    JSValue(double n) : type(VAL_NUMBER), numVal(n) {}
    JSValue(const std::string& s) : type(VAL_STRING), strVal(s) {}
    JSValue(bool b) : type(VAL_BOOL), boolVal(b) {}
    JSValue(const std::vector<JSValue>& arr) : type(VAL_ARRAY), arrVal(arr) {}

    bool isTruthy() const {
        if (type == VAL_BOOL) return boolVal;
        if (type == VAL_NUMBER) return numVal != 0 && !std::isnan(numVal);
        if (type == VAL_STRING) return !strVal.empty();
        if (type == VAL_NULL || type == VAL_UNDEFINED) return false;
        return true;
    }

    std::string coerceToString() const {
        if (type == VAL_NUMBER) {
            if (std::isnan(numVal)) return "NaN";
            if (std::isinf(numVal)) return numVal > 0 ? "Infinity" : "-Infinity";
            if (numVal == (long long)numVal && std::abs(numVal) < 1e15)
                return std::to_string((long long)numVal);
            // general float
            std::ostringstream oss;
            oss << numVal;
            return oss.str();
        }
        if (type == VAL_STRING) return strVal;
        if (type == VAL_BOOL) return boolVal ? "true" : "false";
        if (type == VAL_NULL) return "null";
        if (type == VAL_UNDEFINED) return "undefined";
        if (type == VAL_DATE) return "Date(" + std::to_string((long long)numVal) + ")";
        if (type == VAL_ARRAY) {
            std::string s;
            for (size_t i = 0; i < arrVal.size(); ++i) {
                s += arrVal[i].coerceToString();
                if (i + 1 < arrVal.size()) s += ",";
            }
            return s;
        }
        return "[object Object]";
    }

    double coerceToNumber() const {
        if (type == VAL_NUMBER) return numVal;
        if (type == VAL_STRING) {
            if (strVal.empty()) return 0;
            try { return std::stod(strVal); } catch (...) { return std::nan(""); }
        }
        if (type == VAL_BOOL) return boolVal ? 1.0 : 0.0;
        if (type == VAL_NULL) return 0;
        return std::nan("");
    }

    bool strictEquals(const JSValue& other) const {
        if (type != other.type) return false;
        if (type == VAL_NUMBER) return numVal == other.numVal;
        if (type == VAL_STRING) return strVal == other.strVal;
        if (type == VAL_BOOL) return boolVal == other.boolVal;
        if (type == VAL_NULL || type == VAL_UNDEFINED) return true;
        return false;
    }

    bool looseEquals(const JSValue& other) const {
        // same type => strict
        if (type == other.type) return strictEquals(other);
        // null == undefined
        if ((type == VAL_NULL && other.type == VAL_UNDEFINED) ||
            (type == VAL_UNDEFINED && other.type == VAL_NULL)) return true;
        // number vs string: coerce string to number
        if (type == VAL_NUMBER && other.type == VAL_STRING)
            return numVal == other.coerceToNumber();
        if (type == VAL_STRING && other.type == VAL_NUMBER)
            return coerceToNumber() == other.numVal;
        // bool: convert bool to number
        if (type == VAL_BOOL)
            return JSValue(boolVal ? 1.0 : 0.0).looseEquals(other);
        if (other.type == VAL_BOOL)
            return looseEquals(JSValue(other.boolVal ? 1.0 : 0.0));
        return false;
    }

    void print() const {
        if (type == VAL_NUMBER) {
            if (std::isnan(numVal)) { std::cout << "NaN"; return; }
            if (std::isinf(numVal)) { std::cout << (numVal > 0 ? "Infinity" : "-Infinity"); return; }
            if (numVal == (long long)numVal && std::abs(numVal) < 1e15) {
                std::cout << (long long)numVal; return;
            }
            std::cout << numVal;
        }
        else if (type == VAL_STRING) std::cout << strVal;
        else if (type == VAL_BOOL) std::cout << (boolVal ? "true" : "false");
        else if (type == VAL_NULL) std::cout << "null";
        else if (type == VAL_UNDEFINED) std::cout << "undefined";
        else if (type == VAL_ARRAY) {
            std::cout << "[";
            for (size_t i = 0; i < arrVal.size(); ++i) {
                arrVal[i].print();
                if (i + 1 < arrVal.size()) std::cout << ", ";
            }
            std::cout << "]";
        }
        else if (type == VAL_OBJECT) {
            std::cout << "{ ";
            bool first = true;
            for (auto& kv : objVal) {
                if (!first) std::cout << ", ";
                std::cout << kv.first << ": ";
                kv.second.print();
                first = false;
            }
            std::cout << " }";
        }
        else if (type == VAL_DATE) std::cout << "Date(" << (long long)numVal << ")";
    }
};

class Environment {
public:
    std::map<std::string, JSValue> bindings;
    std::shared_ptr<Environment> outer;

    Environment(std::shared_ptr<Environment> parent = nullptr) : outer(parent) {}

    void assign(const std::string& name, const JSValue& val) {
        bindings[name] = val;
    }

    void update(const std::string& name, const JSValue& val) {
        if (bindings.find(name) != bindings.end()) { bindings[name] = val; return; }
        if (outer) { outer->update(name, val); return; }
        bindings[name] = val; // global fallback
    }

    JSValue get(const std::string& name) const {
        auto it = bindings.find(name);
        if (it != bindings.end()) return it->second;
        if (outer) return outer->get(name);
        return JSValue(JSValue::VAL_UNDEFINED);
    }

    bool has(const std::string& name) const {
        if (bindings.find(name) != bindings.end()) return true;
        if (outer) return outer->has(name);
        return false;
    }
};

struct ReturnException { JSValue value; };
struct BreakException {};
struct ContinueException {};

void runRealEngine(const std::string& code);

#endif