#include "interpreter.h"
#include <sstream>
#include <stdexcept>
#include <cmath>
#include <algorithm>
#include <cctype>

// ─────────────────────────────────────────────
//  Forward declarations
// ─────────────────────────────────────────────
JSValue evaluateExpressionTree(std::vector<Token>& tokens, size_t& idx,
                               std::shared_ptr<Environment> env, int minPrec = 0);
void processExecutionBlock(std::vector<Token>& tokens, size_t& index,
                           std::shared_ptr<Environment> env);

// ─────────────────────────────────────────────
//  LEXER
// ─────────────────────────────────────────────
std::vector<Token> Lexer::tokenize() {
    std::vector<Token> tokens;

    while (pos < src.length()) {
        char c = advance();

        // Whitespace
        if (std::isspace(c)) continue;

        // Single-line comment
        if (c == '/' && peek() == '/') {
            while (pos < src.length() && peek() != '\n') advance();
            continue;
        }
        // Multi-line comment
        if (c == '/' && peek() == '*') {
            advance(); // consume '*'
            while (pos < src.length()) {
                char ch = advance();
                if (ch == '*' && peek() == '/') { advance(); break; }
            }
            continue;
        }

        // Number
        if (std::isdigit(c) || (c == '.' && std::isdigit(peek()))) {
            std::string num(1, c);
            while (std::isdigit(peek()) || peek() == '.') num += advance();
            tokens.push_back({TOKEN_NUMBER, num});
            continue;
        }

        // Identifier / keyword
        if (std::isalpha(c) || c == '_' || c == '$') {
            std::string ident(1, c);
            while (std::isalnum(peek()) || peek() == '_' || peek() == '$') ident += advance();

            if      (ident == "let" || ident == "const" || ident == "var")
                                              tokens.push_back({TOKEN_LET, ident});
            else if (ident == "if")           tokens.push_back({TOKEN_IF, ident});
            else if (ident == "else")         tokens.push_back({TOKEN_ELSE, ident});
            else if (ident == "for")          tokens.push_back({TOKEN_FOR, ident});
            else if (ident == "while")        tokens.push_back({TOKEN_WHILE, ident});
            else if (ident == "do")           tokens.push_back({TOKEN_DO, ident});
            else if (ident == "switch")       tokens.push_back({TOKEN_SWITCH, ident});
            else if (ident == "case")         tokens.push_back({TOKEN_CASE, ident});
            else if (ident == "default")      tokens.push_back({TOKEN_DEFAULT, ident});
            else if (ident == "function")     tokens.push_back({TOKEN_FUNCTION, ident});
            else if (ident == "return")       tokens.push_back({TOKEN_RETURN, ident});
            else if (ident == "new")          tokens.push_back({TOKEN_NEW, ident});
            else if (ident == "break")        tokens.push_back({TOKEN_BREAK, ident});
            else if (ident == "continue")     tokens.push_back({TOKEN_CONTINUE, ident});
            else if (ident == "true")         tokens.push_back({TOKEN_TRUE, ident});
            else if (ident == "false")        tokens.push_back({TOKEN_FALSE, ident});
            else if (ident == "null")         tokens.push_back({TOKEN_NULL, ident});
            else if (ident == "undefined")    tokens.push_back({TOKEN_UNDEFINED, ident});
            else if (ident == "typeof")       tokens.push_back({TOKEN_TYPEOF, ident});
            else if (ident == "console") {
                // peek for .log
                if (peek() == '.') {
                    advance();
                    std::string method;
                    while (std::isalpha(peek())) method += advance();
                    if (method == "log") tokens.push_back({TOKEN_CONSOLE_LOG, "console.log"});
                    else {
                        tokens.push_back({TOKEN_IDENTIFIER, "console"});
                        tokens.push_back({TOKEN_DOT, "."});
                        tokens.push_back({TOKEN_IDENTIFIER, method});
                    }
                } else {
                    tokens.push_back({TOKEN_IDENTIFIER, "console"});
                }
            }
            else tokens.push_back({TOKEN_IDENTIFIER, ident});
            continue;
        }

        // Template literal (backtick)
        if (c == '`') {
            std::string s;
            while (pos < src.length() && peek() != '`') s += advance();
            advance(); // closing backtick
            tokens.push_back({TOKEN_TEMPLATE_STRING, s});
            continue;
        }

        // String literals
        if (c == '"' || c == '\'') {
            char q = c;
            std::string s;
            while (pos < src.length() && peek() != q) {
                char ch = advance();
                if (ch == '\\') {
                    char esc = advance();
                    switch (esc) {
                        case 'n':  s += '\n'; break;
                        case 't':  s += '\t'; break;
                        case 'r':  s += '\r'; break;
                        case '\\': s += '\\'; break;
                        case '\'': s += '\''; break;
                        case '"':  s += '"';  break;
                        default:   s += '\\'; s += esc; break;
                    }
                } else {
                    s += ch;
                }
            }
            advance(); // closing quote
            tokens.push_back({TOKEN_STRING, s});
            continue;
        }

        // Spread operator  ...
        if (c == '.' && peek() == '.' && peek(1) == '.') {
            advance(); advance();
            tokens.push_back({TOKEN_SPREAD, "..."});
            continue;
        }

        // Operators
        switch (c) {
            case '=':
                if (peek() == '=') {
                    advance();
                    if (peek() == '=') advance();
                    tokens.push_back({TOKEN_EQUALS, "==="});
                } else if (peek() == '>') {
                    advance();
                    tokens.push_back({TOKEN_ARROW, "=>"});
                } else {
                    tokens.push_back({TOKEN_ASSIGN, "="});
                }
                break;
            case '!':
                if (peek() == '=') {
                    advance();
                    if (peek() == '=') advance();
                    tokens.push_back({TOKEN_NOT_EQUALS, "!=="});
                } else {
                    tokens.push_back({TOKEN_NOT, "!"});
                }
                break;
            case '+':
                if      (peek() == '=') { advance(); tokens.push_back({TOKEN_PLUS_ASSIGN, "+="}); }
                else if (peek() == '+') { advance(); tokens.push_back({TOKEN_INCREMENT, "++"}); }
                else                    tokens.push_back({TOKEN_PLUS, "+"});
                break;
            case '-':
                if      (peek() == '=') { advance(); tokens.push_back({TOKEN_MINUS_ASSIGN, "-="}); }
                else if (peek() == '-') { advance(); tokens.push_back({TOKEN_DECREMENT, "--"}); }
                else                    tokens.push_back({TOKEN_MINUS, "-"});
                break;
            case '*':
                if      (peek() == '=') { advance(); tokens.push_back({TOKEN_STAR_ASSIGN, "*="}); }
                else if (peek() == '*') { advance(); tokens.push_back({TOKEN_POWER, "**"}); }
                else                    tokens.push_back({TOKEN_STAR, "*"});
                break;
            case '/':
                if (peek() == '=') { advance(); tokens.push_back({TOKEN_SLASH_ASSIGN, "/="}); }
                else                tokens.push_back({TOKEN_SLASH, "/"});
                break;
            case '%':
                if (peek() == '=') { advance(); tokens.push_back({TOKEN_MOD_ASSIGN, "%="}); }
                else                tokens.push_back({TOKEN_MOD, "%"});
                break;
            case '<':
                if (peek() == '=') { advance(); tokens.push_back({TOKEN_LTE, "<="}); }
                else                tokens.push_back({TOKEN_LT, "<"});
                break;
            case '>':
                if (peek() == '=') { advance(); tokens.push_back({TOKEN_GTE, ">="}); }
                else                tokens.push_back({TOKEN_GT, ">"});
                break;
            case '&':
                if (peek() == '&') { advance(); tokens.push_back({TOKEN_AND, "&&"}); }
                break;
            case '|':
                if (peek() == '|') { advance(); tokens.push_back({TOKEN_OR, "||"}); }
                break;
            case '?': tokens.push_back({TOKEN_QUESTION, "?"}); break;
            case '(': tokens.push_back({TOKEN_LPAREN,    "("}); break;
            case ')': tokens.push_back({TOKEN_RPAREN,    ")"}); break;
            case '{': tokens.push_back({TOKEN_LBRACE,    "{"}); break;
            case '}': tokens.push_back({TOKEN_RBRACE,    "}"}); break;
            case '[': tokens.push_back({TOKEN_LBRACKET,  "["}); break;
            case ']': tokens.push_back({TOKEN_RBRACKET,  "]"}); break;
            case ';': tokens.push_back({TOKEN_SEMICOLON, ";"}); break;
            case ',': tokens.push_back({TOKEN_COMMA,     ","}); break;
            case '.': tokens.push_back({TOKEN_DOT,       "."}); break;
            case ':': tokens.push_back({TOKEN_COLON,     ":"}); break;
            default: break; // ignore unknown chars
        }
    }

    tokens.push_back({TOKEN_EOF, ""});
    return tokens;
}

// ─────────────────────────────────────────────
//  Operator precedence
// ─────────────────────────────────────────────
int getOpPrecedence(TokenType t) {
    if (t == TOKEN_OR)                         return 1;
    if (t == TOKEN_AND)                        return 2;
    if (t == TOKEN_EQUALS || t == TOKEN_NOT_EQUALS) return 3;
    if (t == TOKEN_LT || t == TOKEN_GT ||
        t == TOKEN_LTE || t == TOKEN_GTE)      return 4;
    if (t == TOKEN_PLUS || t == TOKEN_MINUS)   return 5;
    if (t == TOKEN_STAR || t == TOKEN_SLASH ||
        t == TOKEN_MOD)                        return 6;
    if (t == TOKEN_POWER)                      return 7;
    return 0;
}

// ─────────────────────────────────────────────
//  Helper: run a callback (map/filter/etc.)
// ─────────────────────────────────────────────
JSValue runCallback(JSValue& fn, std::vector<JSValue> callArgs,
                    std::shared_ptr<Environment> env) {
    auto callEnv = std::make_shared<Environment>(env);
    for (size_t i = 0; i < fn.params.size(); ++i) {
        if (fn.params[i].rfind("...", 0) == 0) {
            std::vector<JSValue> rest;
            for (size_t j = i; j < callArgs.size(); ++j) rest.push_back(callArgs[j]);
            callEnv->assign(fn.params[i].substr(3), JSValue(rest));
            break;
        }
        if (i < callArgs.size()) callEnv->assign(fn.params[i], callArgs[i]);
    }
    Lexer lex(fn.bodySrc);
    auto toks = lex.tokenize();
    size_t idx = 0;
    try {
        while (idx < toks.size() && toks[idx].type != TOKEN_EOF)
            processExecutionBlock(toks, idx, callEnv);
    } catch (ReturnException& ret) {
        return ret.value;
    }
    return JSValue();
}

// ─────────────────────────────────────────────
//  Helper: resolve template literal
// ─────────────────────────────────────────────
static std::string resolveTemplate(const std::string& tmpl,
                                   std::shared_ptr<Environment> env) {
    std::string result;
    size_t i = 0;
    while (i < tmpl.size()) {
        if (tmpl[i] == '$' && i + 1 < tmpl.size() && tmpl[i+1] == '{') {
            i += 2;
            std::string expr;
            int depth = 1;
            while (i < tmpl.size() && depth > 0) {
                if (tmpl[i] == '{') depth++;
                else if (tmpl[i] == '}') { depth--; if (depth == 0) { i++; break; } }
                expr += tmpl[i++];
            }
            Lexer lex(expr);
            auto toks = lex.tokenize();
            size_t idx = 0;
            JSValue val = evaluateExpressionTree(toks, idx, env, 0);
            result += val.coerceToString();
        } else {
            result += tmpl[i++];
        }
    }
    return result;
}

// ─────────────────────────────────────────────
//  Helper: detect if tokens[idx] starts a function/arrow expression
// ─────────────────────────────────────────────
static bool looksLikeFunction(const std::vector<Token>& tokens, size_t idx) {
    size_t sz = tokens.size();
    if (idx >= sz) return false;
    // function keyword
    if (tokens[idx].type == TOKEN_FUNCTION) return true;
    // (params) =>
    if (tokens[idx].type == TOKEN_LPAREN) {
        // scan forward to matching ) then check =>
        size_t j = idx + 1;
        int depth = 1;
        while (j < sz && depth > 0) {
            if (tokens[j].type == TOKEN_LPAREN) depth++;
            else if (tokens[j].type == TOKEN_RPAREN) depth--;
            j++;
        }
        if (j < sz && tokens[j].type == TOKEN_ARROW) return true;
        return false;
    }
    // identifier =>
    if (tokens[idx].type == TOKEN_IDENTIFIER && idx + 1 < sz && tokens[idx+1].type == TOKEN_ARROW)
        return true;
    return false;
}

// ─────────────────────────────────────────────
//  Parse a function/arrow expression
// ─────────────────────────────────────────────
static JSValue parseFunctionExpr(std::vector<Token>& tokens, size_t& idx,
                                 std::shared_ptr<Environment> env) {
    JSValue fn;
    fn.type = JSValue::VAL_FUNCTION;

    if (tokens[idx].type == TOKEN_FUNCTION) {
        idx++; // consume 'function'
        // optional name
        if (tokens[idx].type == TOKEN_IDENTIFIER) idx++;
        idx++; // consume '('
        while (tokens[idx].type != TOKEN_RPAREN) {
            if (tokens[idx].type == TOKEN_SPREAD) {
                idx++;
                fn.params.push_back("..." + tokens[idx++].value);
            } else {
                fn.params.push_back(tokens[idx++].value);
            }
            if (tokens[idx].type == TOKEN_COMMA) idx++;
        }
        idx++; // ')'
        idx++; // '{'
        std::string body;
        int depth = 1;
        while (depth > 0) {
            if (tokens[idx].type == TOKEN_LBRACE) depth++;
            if (tokens[idx].type == TOKEN_RBRACE) depth--;
            if (depth > 0) body += tokens[idx].value + " ";
            idx++;
        }
        fn.bodySrc = body;
        return fn;
    }

    // Arrow function: either (params) => or identifier =>
    if (tokens[idx].type == TOKEN_LPAREN) {
        idx++; // '('
        while (tokens[idx].type != TOKEN_RPAREN) {
            if (tokens[idx].type == TOKEN_SPREAD) {
                idx++;
                fn.params.push_back("..." + tokens[idx++].value);
            } else {
                fn.params.push_back(tokens[idx++].value);
            }
            if (tokens[idx].type == TOKEN_COMMA) idx++;
        }
        idx++; // ')'
    } else {
        // single identifier
        fn.params.push_back(tokens[idx++].value);
    }
    idx++; // '=>'

    if (tokens[idx].type == TOKEN_LBRACE) {
        idx++; // '{'
        std::string body;
        int depth = 1;
        while (depth > 0) {
            if (tokens[idx].type == TOKEN_LBRACE) depth++;
            if (tokens[idx].type == TOKEN_RBRACE) depth--;
            if (depth > 0) body += tokens[idx].value + " ";
            idx++;
        }
        fn.bodySrc = body;
    } else {
        // expression body → wrap in return
        std::string body = "return ";
        // collect until ; , ) ] EOF — but respect parens/brackets
        int depth = 0;
        while (idx < tokens.size() && tokens[idx].type != TOKEN_EOF) {
            TokenType tt = tokens[idx].type;
            if (tt == TOKEN_LPAREN || tt == TOKEN_LBRACKET || tt == TOKEN_LBRACE) depth++;
            if (tt == TOKEN_RPAREN || tt == TOKEN_RBRACKET || tt == TOKEN_RBRACE) {
                if (depth == 0) break;
                depth--;
            }
            if (depth == 0 && (tt == TOKEN_SEMICOLON || tt == TOKEN_COMMA)) break;
            body += tokens[idx].value + " ";
            idx++;
        }
        body += ";";
        fn.bodySrc = body;
    }
    return fn;
}

// ─────────────────────────────────────────────
//  Call a JSValue function
// ─────────────────────────────────────────────
static JSValue callFunction(const JSValue& fn, std::vector<JSValue>& args,
                             std::shared_ptr<Environment> env) {
    if (fn.type != JSValue::VAL_FUNCTION) return JSValue();
    auto callEnv = std::make_shared<Environment>(env);
    for (size_t i = 0; i < fn.params.size(); ++i) {
        if (fn.params[i].rfind("...", 0) == 0) {
            std::vector<JSValue> rest;
            for (size_t j = i; j < args.size(); ++j) rest.push_back(args[j]);
            callEnv->assign(fn.params[i].substr(3), JSValue(rest));
            break;
        }
        JSValue arg;
        if (i < args.size()) arg = args[i];
        callEnv->assign(fn.params[i], arg);
    }
    Lexer lex(fn.bodySrc);
    auto toks = lex.tokenize();
    size_t idx = 0;
    try {
        while (idx < toks.size() && toks[idx].type != TOKEN_EOF)
            processExecutionBlock(toks, idx, callEnv);
    } catch (ReturnException& ret) {
        return ret.value;
    }
    return JSValue();
}

// ─────────────────────────────────────────────
//  String method dispatch
// ─────────────────────────────────────────────
static JSValue callStringMethod(const std::string& method,
                                std::string str,
                                std::vector<JSValue>& args,
                                JSValue& callback,
                                std::shared_ptr<Environment> env) {
    if (method == "length") return JSValue((double)str.size()); // property

    if (method == "toUpperCase" || method == "toLocaleUpperCase") {
        std::string res = str;
        for (char& ch : res) ch = std::toupper((unsigned char)ch);
        return JSValue(res);
    }
    if (method == "toLowerCase" || method == "toLocaleLowerCase") {
        std::string res = str;
        for (char& ch : res) ch = std::tolower((unsigned char)ch);
        return JSValue(res);
    }
    if (method == "trim") {
        size_t s = str.find_first_not_of(" \t\r\n");
        size_t e = str.find_last_not_of(" \t\r\n");
        return JSValue(s == std::string::npos ? "" : str.substr(s, e - s + 1));
    }
    if (method == "trimStart" || method == "trimLeft") {
        size_t s = str.find_first_not_of(" \t\r\n");
        return JSValue(s == std::string::npos ? "" : str.substr(s));
    }
    if (method == "trimEnd" || method == "trimRight") {
        size_t e = str.find_last_not_of(" \t\r\n");
        return JSValue(e == std::string::npos ? "" : str.substr(0, e + 1));
    }
    if (method == "includes") {
        return JSValue(str.find(args.empty() ? "" : args[0].coerceToString()) != std::string::npos);
    }
    if (method == "startsWith") {
        std::string prefix = args.empty() ? "" : args[0].coerceToString();
        return JSValue(str.size() >= prefix.size() && str.substr(0, prefix.size()) == prefix);
    }
    if (method == "endsWith") {
        std::string suf = args.empty() ? "" : args[0].coerceToString();
        return JSValue(str.size() >= suf.size() &&
                       str.compare(str.size() - suf.size(), suf.size(), suf) == 0);
    }
    if (method == "indexOf") {
        std::string sub = args.empty() ? "" : args[0].coerceToString();
        size_t p = str.find(sub);
        return JSValue(p == std::string::npos ? -1.0 : (double)p);
    }
    if (method == "lastIndexOf") {
        std::string sub = args.empty() ? "" : args[0].coerceToString();
        size_t p = str.rfind(sub);
        return JSValue(p == std::string::npos ? -1.0 : (double)p);
    }
    if (method == "slice" || method == "substring") {
        int len = (int)str.size();
        int start = args.empty() ? 0 : (int)args[0].coerceToNumber();
        int end   = args.size() < 2 ? len : (int)args[1].coerceToNumber();
        if (method == "slice") {
            if (start < 0) start = std::max(0, len + start);
            if (end   < 0) end   = std::max(0, len + end);
        } else {
            // substring: negatives become 0, swap if start > end
            if (start < 0) start = 0; if (end < 0) end = 0;
            if (start > end) std::swap(start, end);
        }
        start = std::min(start, len);
        end   = std::min(end,   len);
        return JSValue(start <= end ? str.substr(start, end - start) : "");
    }
    if (method == "charAt") {
        int i = args.empty() ? 0 : (int)args[0].coerceToNumber();
        if (i < 0 || i >= (int)str.size()) return JSValue(std::string(""));
        return JSValue(std::string(1, str[i]));
    }
    if (method == "charCodeAt") {
        int i = args.empty() ? 0 : (int)args[0].coerceToNumber();
        if (i < 0 || i >= (int)str.size()) return JSValue(std::nan(""));
        return JSValue((double)(unsigned char)str[i]);
    }
    if (method == "replace") {
        if (args.size() < 2) return JSValue(str);
        std::string pat = args[0].coerceToString();
        std::string rep = args[1].coerceToString();
        size_t p = str.find(pat);
        if (p != std::string::npos) str.replace(p, pat.size(), rep);
        return JSValue(str);
    }
    if (method == "replaceAll") {
        if (args.size() < 2) return JSValue(str);
        std::string pat = args[0].coerceToString();
        std::string rep = args[1].coerceToString();
        if (pat.empty()) return JSValue(str);
        size_t p = 0;
        while ((p = str.find(pat, p)) != std::string::npos) {
            str.replace(p, pat.size(), rep);
            p += rep.size();
        }
        return JSValue(str);
    }
    if (method == "split") {
        std::string delim = args.empty() ? "" : args[0].coerceToString();
        std::vector<JSValue> parts;
        if (delim.empty()) {
            for (char ch : str) parts.push_back(JSValue(std::string(1, ch)));
        } else {
            size_t p = 0, found;
            while ((found = str.find(delim, p)) != std::string::npos) {
                parts.push_back(JSValue(str.substr(p, found - p)));
                p = found + delim.size();
            }
            parts.push_back(JSValue(str.substr(p)));
        }
        return JSValue(parts);
    }
    if (method == "repeat") {
        int n = args.empty() ? 0 : (int)args[0].coerceToNumber();
        std::string res;
        for (int i = 0; i < n; ++i) res += str;
        return JSValue(res);
    }
    if (method == "padStart") {
        int target = args.empty() ? 0 : (int)args[0].coerceToNumber();
        std::string pad = args.size() < 2 ? " " : args[1].coerceToString();
        std::string res = str;
        while ((int)res.size() < target) res = pad + res;
        return JSValue(res.substr(res.size() - std::max((int)res.size(), target)));
    }
    if (method == "padEnd") {
        int target = args.empty() ? 0 : (int)args[0].coerceToNumber();
        std::string pad = args.size() < 2 ? " " : args[1].coerceToString();
        std::string res = str;
        while ((int)res.size() < target) res += pad;
        return JSValue(res.substr(0, target));
    }
    if (method == "concat") {
        for (auto& a : args) str += a.coerceToString();
        return JSValue(str);
    }
    return JSValue();
}

// ─────────────────────────────────────────────
//  Array method dispatch
// ─────────────────────────────────────────────
static JSValue callArrayMethod(const std::string& method,
                               JSValue& target,          // mutable reference (for push/pop/etc)
                               const std::string& varName,
                               std::vector<JSValue>& args,
                               JSValue& callback,
                               std::shared_ptr<Environment> env) {
    auto& arr = target.arrVal;

    if (method == "length") return JSValue((double)arr.size());

    if (method == "push") {
        for (auto& a : args) arr.push_back(a);
        env->update(varName, target);
        return JSValue((double)arr.size());
    }
    if (method == "pop") {
        if (arr.empty()) return JSValue();
        JSValue val = arr.back(); arr.pop_back();
        env->update(varName, target);
        return val;
    }
    if (method == "shift") {
        if (arr.empty()) return JSValue();
        JSValue val = arr.front(); arr.erase(arr.begin());
        env->update(varName, target);
        return val;
    }
    if (method == "unshift") {
        for (int i = (int)args.size() - 1; i >= 0; --i)
            arr.insert(arr.begin(), args[i]);
        env->update(varName, target);
        return JSValue((double)arr.size());
    }
    if (method == "reverse") {
        std::reverse(arr.begin(), arr.end());
        env->update(varName, target);
        return target;
    }
    if (method == "sort") {
        if (callback.type == JSValue::VAL_FUNCTION) {
            std::sort(arr.begin(), arr.end(), [&](const JSValue& a, const JSValue& b) {
                std::vector<JSValue> cargs = {a, b};
                JSValue res = callFunction(callback, cargs, env);
                return res.coerceToNumber() < 0;
            });
        } else {
            std::sort(arr.begin(), arr.end(), [](const JSValue& a, const JSValue& b) {
                return a.coerceToString() < b.coerceToString();
            });
        }
        env->update(varName, target);
        return target;
    }
    if (method == "slice") {
        int len = (int)arr.size();
        int s = args.empty() ? 0 : (int)args[0].coerceToNumber();
        int e = args.size() < 2 ? len : (int)args[1].coerceToNumber();
        if (s < 0) s = std::max(0, len + s);
        if (e < 0) e = std::max(0, len + e);
        s = std::min(s, len); e = std::min(e, len);
        std::vector<JSValue> res(arr.begin() + s, arr.begin() + std::max(s, e));
        return JSValue(res);
    }
    if (method == "splice") {
        int len = (int)arr.size();
        int start = args.empty() ? 0 : (int)args[0].coerceToNumber();
        if (start < 0) start = std::max(0, len + start);
        start = std::min(start, len);
        int delCount = args.size() < 2 ? len - start : (int)args[1].coerceToNumber();
        delCount = std::max(0, std::min(delCount, len - start));
        std::vector<JSValue> removed(arr.begin() + start, arr.begin() + start + delCount);
        arr.erase(arr.begin() + start, arr.begin() + start + delCount);
        for (size_t i = 2; i < args.size(); ++i)
            arr.insert(arr.begin() + start + (i - 2), args[i]);
        env->update(varName, target);
        return JSValue(removed);
    }
    if (method == "concat") {
        std::vector<JSValue> res = arr;
        for (auto& a : args) {
            if (a.type == JSValue::VAL_ARRAY) for (auto& item : a.arrVal) res.push_back(item);
            else res.push_back(a);
        }
        return JSValue(res);
    }
    if (method == "includes") {
        for (auto& el : arr) if (el.looseEquals(args.empty() ? JSValue() : args[0])) return JSValue(true);
        return JSValue(false);
    }
    if (method == "indexOf") {
        JSValue needle = args.empty() ? JSValue() : args[0];
        for (size_t i = 0; i < arr.size(); ++i)
            if (arr[i].strictEquals(needle)) return JSValue((double)i);
        return JSValue(-1.0);
    }
    if (method == "lastIndexOf") {
        JSValue needle = args.empty() ? JSValue() : args[0];
        for (int i = (int)arr.size() - 1; i >= 0; --i)
            if (arr[i].strictEquals(needle)) return JSValue((double)i);
        return JSValue(-1.0);
    }
    if (method == "join") {
        std::string delim = args.empty() ? "," : args[0].coerceToString();
        std::string s;
        for (size_t i = 0; i < arr.size(); ++i) {
            s += arr[i].coerceToString();
            if (i + 1 < arr.size()) s += delim;
        }
        return JSValue(s);
    }
    if (method == "map") {
        std::vector<JSValue> res;
        for (size_t i = 0; i < arr.size(); ++i) {
            std::vector<JSValue> cargs = {arr[i], JSValue((double)i), target};
            res.push_back(callFunction(callback, cargs, env));
        }
        return JSValue(res);
    }
    if (method == "filter") {
        std::vector<JSValue> res;
        for (size_t i = 0; i < arr.size(); ++i) {
            std::vector<JSValue> cargs = {arr[i], JSValue((double)i), target};
            if (callFunction(callback, cargs, env).isTruthy()) res.push_back(arr[i]);
        }
        return JSValue(res);
    }
    if (method == "find") {
        for (size_t i = 0; i < arr.size(); ++i) {
            std::vector<JSValue> cargs = {arr[i], JSValue((double)i), target};
            if (callFunction(callback, cargs, env).isTruthy()) return arr[i];
        }
        return JSValue();
    }
    if (method == "findIndex") {
        for (size_t i = 0; i < arr.size(); ++i) {
            std::vector<JSValue> cargs = {arr[i], JSValue((double)i), target};
            if (callFunction(callback, cargs, env).isTruthy()) return JSValue((double)i);
        }
        return JSValue(-1.0);
    }
    if (method == "some") {
        for (size_t i = 0; i < arr.size(); ++i) {
            std::vector<JSValue> cargs = {arr[i], JSValue((double)i), target};
            if (callFunction(callback, cargs, env).isTruthy()) return JSValue(true);
        }
        return JSValue(false);
    }
    if (method == "every") {
        for (size_t i = 0; i < arr.size(); ++i) {
            std::vector<JSValue> cargs = {arr[i], JSValue((double)i), target};
            if (!callFunction(callback, cargs, env).isTruthy()) return JSValue(false);
        }
        return JSValue(true);
    }
    if (method == "reduce") {
        JSValue acc;
        size_t start = 0;
        if (!args.empty()) { acc = args[0]; start = 0; }
        else { if (arr.empty()) return JSValue(); acc = arr[0]; start = 1; }
        for (size_t i = start; i < arr.size(); ++i) {
            std::vector<JSValue> cargs = {acc, arr[i], JSValue((double)i), target};
            acc = callFunction(callback, cargs, env);
        }
        return acc;
    }
    if (method == "reduceRight") {
        JSValue acc;
        int start = (int)arr.size() - 1;
        if (!args.empty()) { acc = args[0]; }
        else { if (arr.empty()) return JSValue(); acc = arr.back(); start--; }
        for (int i = start; i >= 0; --i) {
            std::vector<JSValue> cargs = {acc, arr[i], JSValue((double)i), target};
            acc = callFunction(callback, cargs, env);
        }
        return acc;
    }
    if (method == "flat") {
        std::vector<JSValue> res;
        for (auto& el : arr) {
            if (el.type == JSValue::VAL_ARRAY)
                for (auto& sub : el.arrVal) res.push_back(sub);
            else res.push_back(el);
        }
        return JSValue(res);
    }
    if (method == "forEach") {
        for (size_t i = 0; i < arr.size(); ++i) {
            std::vector<JSValue> cargs = {arr[i], JSValue((double)i), target};
            callFunction(callback, cargs, env);
        }
        return JSValue();
    }
    if (method == "fill") {
        JSValue fillVal = args.empty() ? JSValue() : args[0];
        int s = args.size() < 2 ? 0 : (int)args[1].coerceToNumber();
        int e = args.size() < 3 ? (int)arr.size() : (int)args[2].coerceToNumber();
        for (int i = s; i < e && i < (int)arr.size(); ++i) arr[i] = fillVal;
        env->update(varName, target);
        return target;
    }
    return JSValue();
}

// ─────────────────────────────────────────────
//  Evaluate a "postfix chain" (., [], (), ++ --)
//  on a JSValue result; also handles chained calls
// ─────────────────────────────────────────────
static std::vector<JSValue> parseArgList(std::vector<Token>& tokens, size_t& idx,
                                          std::shared_ptr<Environment> env,
                                          JSValue* callbackOut = nullptr) {
    std::vector<JSValue> args;
    idx++; // consume '('
    while (idx < tokens.size() && tokens[idx].type != TOKEN_RPAREN) {
        if (tokens[idx].type == TOKEN_SPREAD) {
            idx++;
            JSValue spreadVal = evaluateExpressionTree(tokens, idx, env, 0);
            if (spreadVal.type == JSValue::VAL_ARRAY)
                for (auto& item : spreadVal.arrVal) args.push_back(item);
        } else if (callbackOut && looksLikeFunction(tokens, idx)) {
            *callbackOut = parseFunctionExpr(tokens, idx, env);
        } else {
            args.push_back(evaluateExpressionTree(tokens, idx, env, 0));
        }
        if (idx < tokens.size() && tokens[idx].type == TOKEN_COMMA) idx++;
    }
    if (idx < tokens.size() && tokens[idx].type == TOKEN_RPAREN) idx++;
    return args;
}

// ─────────────────────────────────────────────
//  Main expression evaluator
// ─────────────────────────────────────────────
JSValue evaluateExpressionTree(std::vector<Token>& tokens, size_t& idx,
                               std::shared_ptr<Environment> env, int minPrec) {
    size_t sz = tokens.size();

    // ── Prefix: typeof ──────────────────────────
    if (idx < sz && tokens[idx].type == TOKEN_TYPEOF) {
        idx++;
        JSValue val = evaluateExpressionTree(tokens, idx, env, 7); 
        switch (val.type) {
            case JSValue::VAL_NUMBER:   return JSValue(std::string("number"));
            case JSValue::VAL_STRING:   return JSValue(std::string("string"));
            case JSValue::VAL_BOOL:     return JSValue(std::string("boolean"));
            case JSValue::VAL_NULL:     return JSValue(std::string("object"));
            case JSValue::VAL_UNDEFINED:return JSValue(std::string("undefined"));
            case JSValue::VAL_FUNCTION: return JSValue(std::string("function"));
            default:                    return JSValue(std::string("object"));
        }
    }

    // ── Prefix: new ────────────────────────────
    if (idx < sz && tokens[idx].type == TOKEN_NEW) {
        idx++;
        std::string className = tokens[idx++].value;
        std::vector<JSValue> args;
        if (idx < sz && tokens[idx].type == TOKEN_LPAREN) {
            idx++;
            while (idx < sz && tokens[idx].type != TOKEN_RPAREN) {
                args.push_back(evaluateExpressionTree(tokens, idx, env, 0));
                if (idx < sz && tokens[idx].type == TOKEN_COMMA) idx++;
            }
            if (idx < sz) idx++; // ')'
        }
        if (className == "Date") {
            JSValue d(JSValue::VAL_DATE);
            if (!args.empty()) d.numVal = args[0].coerceToNumber();
            else {
                auto now = std::chrono::system_clock::now();
                d.numVal = (double)std::chrono::duration_cast<std::chrono::milliseconds>(
                    now.time_since_epoch()).count();
            }
            return d;
        }
        JSValue ctor = env->get(className);
        if (ctor.type == JSValue::VAL_FUNCTION) {
            JSValue obj; obj.type = JSValue::VAL_OBJECT;
            callFunction(ctor, args, env);
            return obj;
        }
        return JSValue();
    }

    // ── Function / arrow expression ─────────────
    if (idx < sz && looksLikeFunction(tokens, idx)) {
        return parseFunctionExpr(tokens, idx, env);
    }

    // ── Prefix: unary minus ─────────────────────
    if (idx < sz && tokens[idx].type == TOKEN_MINUS) {
        idx++;
        JSValue val = evaluateExpressionTree(tokens, idx, env, 7);
        return JSValue(-val.coerceToNumber());
    }

    // ── Prefix: unary plus ──────────────────────
    if (idx < sz && tokens[idx].type == TOKEN_PLUS) {
        idx++;
        JSValue val = evaluateExpressionTree(tokens, idx, env, 7);
        return JSValue(val.coerceToNumber());
    }

    // ── Prefix: logical NOT ─────────────────────
    if (idx < sz && tokens[idx].type == TOKEN_NOT) {
        idx++;
        JSValue val = evaluateExpressionTree(tokens, idx, env, 7);
        return JSValue(!val.isTruthy());
    }

    // ── Prefix: pre-increment / decrement ───────
    if (idx < sz && (tokens[idx].type == TOKEN_INCREMENT || tokens[idx].type == TOKEN_DECREMENT)) {
        TokenType op = tokens[idx].type; idx++;
        if (idx < sz && tokens[idx].type == TOKEN_IDENTIFIER) {
            std::string name = tokens[idx++].value;
            JSValue val = env->get(name);
            double newNum = val.coerceToNumber() + (op == TOKEN_INCREMENT ? 1 : -1);
            JSValue newVal(newNum);
            env->update(name, newVal);
            return newVal;
        }
        return JSValue();
    }

    // ── Atom ─────────────────────────────────────
    if (idx >= sz) return JSValue();
    Token t = tokens[idx++];

    JSValue left;
    std::string leftVarName; 

    switch (t.type) {
        case TOKEN_NUMBER:    left = JSValue(std::stod(t.value)); break;
        case TOKEN_STRING:    left = JSValue(t.value); break;
        case TOKEN_TEMPLATE_STRING: left = JSValue(resolveTemplate(t.value, env)); break;
        case TOKEN_TRUE:      left = JSValue(true); break;
        case TOKEN_FALSE:     left = JSValue(false); break;
        case TOKEN_NULL:      left = JSValue(JSValue::VAL_NULL); break;
        case TOKEN_UNDEFINED: left = JSValue(JSValue::VAL_UNDEFINED); break;

        case TOKEN_LPAREN: {
            left = evaluateExpressionTree(tokens, idx, env, 0);
            if (idx < sz && tokens[idx].type == TOKEN_RPAREN) idx++;
            break;
        }

        // Array literal  [e1, e2, ...]
        case TOKEN_LBRACKET: {
            std::vector<JSValue> arr;
            while (idx < sz && tokens[idx].type != TOKEN_RBRACKET) {
                if (tokens[idx].type == TOKEN_SPREAD) {
                    idx++;
                    JSValue spreadVal = evaluateExpressionTree(tokens, idx, env, 0);
                    if (spreadVal.type == JSValue::VAL_ARRAY)
                        for (auto& item : spreadVal.arrVal) arr.push_back(item);
                    else arr.push_back(spreadVal);
                } else if (tokens[idx].type == TOKEN_COMMA) {
                    arr.push_back(JSValue()); 
                    idx++;
                    continue;
                } else {
                    arr.push_back(evaluateExpressionTree(tokens, idx, env, 0));
                }
                if (idx < sz && tokens[idx].type == TOKEN_COMMA) idx++;
            }
            if (idx < sz) idx++; // ']'
            left = JSValue(arr);
            break;
        }

        // Object literal  {k: v, ...}
        case TOKEN_LBRACE: {
            std::map<std::string, JSValue> fields;
            while (idx < sz && tokens[idx].type != TOKEN_RBRACE) {
                std::string key;
                if (tokens[idx].type == TOKEN_SPREAD) {
                    idx++;
                    JSValue src = evaluateExpressionTree(tokens, idx, env, 0);
                    if (src.type == JSValue::VAL_OBJECT)
                        for (auto& kv : src.objVal) fields[kv.first] = kv.second;
                    if (idx < sz && tokens[idx].type == TOKEN_COMMA) idx++;
                    continue;
                }
                if (tokens[idx].type == TOKEN_LBRACKET) {
                    idx++;
                    JSValue keyVal = evaluateExpressionTree(tokens, idx, env, 0);
                    if (idx < sz && tokens[idx].type == TOKEN_RBRACKET) idx++;
                    key = keyVal.coerceToString();
                } else {
                    key = tokens[idx++].value;
                }
                if (idx < sz && tokens[idx].type == TOKEN_COLON) {
                    idx++;
                    fields[key] = evaluateExpressionTree(tokens, idx, env, 0);
                } else {
                    fields[key] = env->get(key);
                }
                if (idx < sz && tokens[idx].type == TOKEN_COMMA) idx++;
            }
            if (idx < sz) idx++; // '}'
            left.type = JSValue::VAL_OBJECT;
            left.objVal = fields;
            break;
        }

        case TOKEN_IDENTIFIER: {
            std::string name = t.value;
            leftVarName = name;

            // Built-ins: Math
            if (name == "Math" && idx < sz && tokens[idx].type == TOKEN_DOT) {
                idx++;
                std::string prop = tokens[idx++].value;
                if (prop == "PI") { left = JSValue(M_PI); break; }
                if (prop == "E")  { left = JSValue(M_E);  break; }
                if (prop == "LN2") { left = JSValue(M_LN2); break; }
                if (prop == "SQRT2") { left = JSValue(M_SQRT2); break; }
                if (prop == "Infinity" || prop == "POSITIVE_INFINITY")
                    { left = JSValue(std::numeric_limits<double>::infinity()); break; }
                if (idx < sz && tokens[idx].type == TOKEN_LPAREN) {
                    JSValue cb;
                    auto args = parseArgList(tokens, idx, env, &cb);
                    if (prop == "floor")  { left = JSValue(std::floor(args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "ceil")   { left = JSValue(std::ceil (args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "round")  { left = JSValue(std::round(args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "abs")    { left = JSValue(std::abs  (args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "sqrt")   { left = JSValue(std::sqrt (args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "cbrt")   { left = JSValue(std::cbrt (args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "log")    { left = JSValue(std::log  (args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "log2")   { left = JSValue(std::log2 (args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "log10")  { left = JSValue(std::log10(args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "sin")    { left = JSValue(std::sin  (args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "cos")    { left = JSValue(std::cos  (args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "tan")    { left = JSValue(std::tan  (args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "exp")    { left = JSValue(std::exp  (args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "trunc")  { left = JSValue(std::trunc(args.empty() ? 0 : args[0].coerceToNumber())); break; }
                    if (prop == "sign") {
                        double v = args.empty() ? 0 : args[0].coerceToNumber();
                        left = JSValue(v > 0 ? 1.0 : (v < 0 ? -1.0 : 0.0)); break;
                    }
                    if (prop == "pow") { left = JSValue(std::pow(args[0].coerceToNumber(), args.size() > 1 ? args[1].coerceToNumber() : 0)); break; }
                    if (prop == "max") {
                        double m = -std::numeric_limits<double>::infinity();
                        for (auto& a : args) m = std::max(m, a.coerceToNumber());
                        left = JSValue(m); break;
                    }
                    if (prop == "min") {
                        double m = std::numeric_limits<double>::infinity();
                        for (auto& a : args) m = std::min(m, a.coerceToNumber());
                        left = JSValue(m); break;
                    }
                    if (prop == "random") { left = JSValue((double)std::rand() / RAND_MAX); break; }
                    if (prop == "hypot") {
                        double s = 0;
                        for (auto& a : args) { double v = a.coerceToNumber(); s += v*v; }
                        left = JSValue(std::sqrt(s)); break;
                    }
                    if (prop == "clz32") {
                        unsigned int v = (unsigned int)(int)args[0].coerceToNumber();
                        left = JSValue(v == 0 ? 32.0 : (double)__builtin_clz(v)); break;
                    }
                    left = JSValue(); break;
                }
                left = JSValue(); break;
            }

            // Built-in: Date.now()
            if (name == "Date" && idx < sz && tokens[idx].type == TOKEN_DOT) {
                size_t save = idx;
                idx++;
                if (idx < sz && tokens[idx].value == "now") {
                    idx++;
                    if (idx < sz && tokens[idx].type == TOKEN_LPAREN) {
                        idx++; idx++; 
                        auto now = std::chrono::system_clock::now();
                        left = JSValue((double)std::chrono::duration_cast<std::chrono::milliseconds>(
                            now.time_since_epoch()).count());
                        break;
                    }
                }
                idx = save; 
                left = env->get(name);
                break;
            }

            // Global functions
            if (name == "parseInt" || name == "parseFloat" || name == "Number" ||
                name == "String" || name == "Boolean" || name == "isNaN" ||
                name == "isFinite" || name == "Array" || name == "Object") {
                if (idx < sz && tokens[idx].type == TOKEN_LPAREN) {
                    JSValue cb;
                    auto args = parseArgList(tokens, idx, env, &cb);
                    JSValue arg = args.empty() ? JSValue() : args[0];
                    if (name == "parseInt") {
                        int base = args.size() > 1 ? (int)args[1].coerceToNumber() : 10;
                        try {
                            std::string s = arg.coerceToString();
                            size_t p = s.find_first_not_of(" \t\r\n");
                            if (p == std::string::npos) { left = JSValue(std::nan("")); break; }
                            s = s.substr(p);
                            left = JSValue((double)std::stoll(s, nullptr, base));
                        } catch (...) { left = JSValue(std::nan("")); }
                        break;
                    }
                    if (name == "parseFloat") {
                        try { left = JSValue(std::stod(arg.coerceToString())); }
                        catch (...) { left = JSValue(std::nan("")); }
                        break;
                    }
                    if (name == "Number") { left = JSValue(arg.coerceToNumber()); break; }
                    if (name == "String") { left = JSValue(arg.coerceToString()); break; }
                    if (name == "Boolean") { left = JSValue(arg.isTruthy()); break; }
                    if (name == "isNaN")  { left = JSValue(std::isnan(arg.coerceToNumber())); break; }
                    if (name == "isFinite"){ left = JSValue(std::isfinite(arg.coerceToNumber())); break; }
                    if (name == "Array") {
                        if (args.size() == 1 && args[0].type == JSValue::VAL_NUMBER) {
                            std::vector<JSValue> a((size_t)args[0].numVal);
                            left = JSValue(a);
                        } else {
                            left = JSValue(args);
                        }
                        break;
                    }
                    if (name == "Object") {
                        if (arg.type == JSValue::VAL_OBJECT) left = arg;
                        else { left.type = JSValue::VAL_OBJECT; }
                        break;
                    }
                }
            }

            left = env->get(name);
            break;
        }

        default:
            break;
    }

    // ── Postfix chain: . [] () ++ -- ────────────
    while (idx < sz) {
        TokenType tt = tokens[idx].type;

        // Property access: .prop
        if (tt == TOKEN_DOT) {
            idx++;
            if (idx >= sz) break;
            std::string prop = tokens[idx++].value;

            if (prop == "length") {
                if (left.type == JSValue::VAL_STRING)
                    left = JSValue((double)left.strVal.size());
                else if (left.type == JSValue::VAL_ARRAY)
                    left = JSValue((double)left.arrVal.size());
                else
                    left = JSValue((double)0);
                leftVarName = "";
                continue;
            }

            if (idx < sz && tokens[idx].type == TOKEN_LPAREN) {
                JSValue callback;
                auto args = parseArgList(tokens, idx, env, &callback);

                if (left.type == JSValue::VAL_ARRAY) {
                    std::string vn = leftVarName;
                    JSValue arrCopy = left;
                    JSValue result = callArrayMethod(prop, arrCopy, vn, args, callback, env);
                    if (!vn.empty()) left = env->get(vn); 
                    left = result;
                    leftVarName = "";
                    continue;
                }
                if (left.type == JSValue::VAL_STRING) {
                    left = callStringMethod(prop, left.strVal, args, callback, env);
                    leftVarName = "";
                    continue;
                }
                if (left.type == JSValue::VAL_OBJECT) {
                    auto it = left.objVal.find(prop);
                    if (it != left.objVal.end() && it->second.type == JSValue::VAL_FUNCTION) {
                        left = callFunction(it->second, args, env);
                        leftVarName = "";
                        continue;
                    }
                }
                left = JSValue();
                leftVarName = "";
                continue;
            }

            if (left.type == JSValue::VAL_OBJECT) {
                auto it = left.objVal.find(prop);
                left = (it != left.objVal.end()) ? it->second : JSValue();
            } else if (left.type == JSValue::VAL_DATE && prop == "getTime") {
                left = JSValue(left.numVal);
            } else {
                left = JSValue();
            }
            leftVarName = "";
            continue;
        }

        // Computed access: [expr]
        if (tt == TOKEN_LBRACKET) {
            idx++;
            JSValue keyVal = evaluateExpressionTree(tokens, idx, env, 0);
            if (idx < sz && tokens[idx].type == TOKEN_RBRACKET) idx++;

            if (left.type == JSValue::VAL_ARRAY) {
                int ki = (int)keyVal.coerceToNumber();
                left = (ki >= 0 && ki < (int)left.arrVal.size()) ? left.arrVal[ki] : JSValue();
            } else if (left.type == JSValue::VAL_STRING) {
                int ki = (int)keyVal.coerceToNumber();
                if (ki >= 0 && ki < (int)left.strVal.size())
                    left = JSValue(std::string(1, left.strVal[ki]));
                else left = JSValue();
            } else if (left.type == JSValue::VAL_OBJECT) {
                std::string k = keyVal.coerceToString();
                auto it = left.objVal.find(k);
                left = (it != left.objVal.end()) ? it->second : JSValue();
            }
            leftVarName = "";
            continue;
        }

        // Call: (args)
        if (tt == TOKEN_LPAREN) {
            JSValue callback;
            auto args = parseArgList(tokens, idx, env, &callback);
            left = callFunction(left, args, env);
            leftVarName = "";
            continue;
        }

        // Post-increment / decrement
        if (tt == TOKEN_INCREMENT || tt == TOKEN_DECREMENT) {
            idx++;
            if (!leftVarName.empty()) {
                JSValue orig = left;
                double newNum = left.coerceToNumber() + (tt == TOKEN_INCREMENT ? 1 : -1);
                env->update(leftVarName, JSValue(newNum));
                left = orig; 
            }
            leftVarName = "";
            continue;
        }

        // Ternary: ? : 
        if (tt == TOKEN_QUESTION) {
            idx++;
            JSValue thenVal = evaluateExpressionTree(tokens, idx, env, 0);
            if (idx < sz && tokens[idx].type == TOKEN_COLON) idx++;
            JSValue elseVal = evaluateExpressionTree(tokens, idx, env, 0);
            left = left.isTruthy() ? thenVal : elseVal;
            leftVarName = "";
            continue;
        }

        // Binary operators
        int prec = getOpPrecedence(tt);
        if (prec == 0 || prec < minPrec) break;

        Token op = tokens[idx++];
        JSValue right = evaluateExpressionTree(tokens, idx, env, prec + (op.type == TOKEN_POWER ? 0 : 1));

        switch (op.type) {
            case TOKEN_PLUS:
                if (left.type == JSValue::VAL_STRING || right.type == JSValue::VAL_STRING)
                    left = JSValue(left.coerceToString() + right.coerceToString());
                else
                    left = JSValue(left.coerceToNumber() + right.coerceToNumber());
                break;
            case TOKEN_MINUS:  left = JSValue(left.coerceToNumber() - right.coerceToNumber()); break;
            case TOKEN_STAR:   left = JSValue(left.coerceToNumber() * right.coerceToNumber()); break;
            case TOKEN_SLASH:  left = JSValue(left.coerceToNumber() / right.coerceToNumber()); break;
            case TOKEN_MOD:    left = JSValue(std::fmod(left.coerceToNumber(), right.coerceToNumber())); break;
            case TOKEN_POWER:  left = JSValue(std::pow(left.coerceToNumber(), right.coerceToNumber())); break;
            case TOKEN_EQUALS: left = JSValue(left.looseEquals(right)); break;
            case TOKEN_NOT_EQUALS: left = JSValue(!left.looseEquals(right)); break;
            case TOKEN_LT:  left = JSValue(left.coerceToNumber() < right.coerceToNumber()); break;
            case TOKEN_GT:  left = JSValue(left.coerceToNumber() > right.coerceToNumber()); break;
            case TOKEN_LTE: left = JSValue(left.coerceToNumber() <= right.coerceToNumber()); break;
            case TOKEN_GTE: left = JSValue(left.coerceToNumber() >= right.coerceToNumber()); break;
            case TOKEN_AND: left = left.isTruthy() ? right : left; break;
            case TOKEN_OR:  left = left.isTruthy() ? left  : right; break;
            default: break;
        }
        leftVarName = "";
    }

    return left;
}

// ─────────────────────────────────────────────
//  Skip a block { ... } or single statement
// ─────────────────────────────────────────────
static void skipBlock(std::vector<Token>& tokens, size_t& idx) {
    size_t sz = tokens.size();
    if (idx < sz && tokens[idx].type == TOKEN_LBRACE) {
        idx++; // consume '{'
        int depth = 1;
        while (idx < sz && depth > 0) {
            if (tokens[idx].type == TOKEN_LBRACE) depth++;
            else if (tokens[idx].type == TOKEN_RBRACE) depth--;
            idx++;
        }
    } else {
        while (idx < sz && tokens[idx].type != TOKEN_SEMICOLON &&
               tokens[idx].type != TOKEN_EOF)
            idx++;
        if (idx < sz && tokens[idx].type == TOKEN_SEMICOLON) idx++;
    }
}

// ─────────────────────────────────────────────
//  Execute a block { ... } or single statement
// ─────────────────────────────────────────────
static void execBlock(std::vector<Token>& tokens, size_t& idx,
                      std::shared_ptr<Environment> env) {
    size_t sz = tokens.size();
    if (idx < sz && tokens[idx].type == TOKEN_LBRACE) {
        idx++; // consume '{'
        while (idx < sz && tokens[idx].type != TOKEN_RBRACE && tokens[idx].type != TOKEN_EOF)
            processExecutionBlock(tokens, idx, env);
        if (idx < sz && tokens[idx].type == TOKEN_RBRACE) idx++; // '}'
    } else {
        processExecutionBlock(tokens, idx, env);
    }
}

// ─────────────────────────────────────────────
//  Statement processor
// ─────────────────────────────────────────────
void processExecutionBlock(std::vector<Token>& tokens, size_t& index,
                           std::shared_ptr<Environment> env) {
    size_t sz = tokens.size();
    if (index >= sz || tokens[index].type == TOKEN_EOF) return;

    Token& cur = tokens[index];

    // ── Variable declaration ─────────────────────
    if (cur.type == TOKEN_LET || cur.type == TOKEN_CONST) {
        index++;
        while (index < sz) {
            std::string varName;
            if (tokens[index].type == TOKEN_LBRACKET) {
                index++;
                std::vector<std::string> names;
                while (index < sz && tokens[index].type != TOKEN_RBRACKET) {
                    if (tokens[index].type == TOKEN_COMMA) { names.push_back(""); index++; continue; }
                    if (tokens[index].type == TOKEN_SPREAD) {
                        index++;
                        names.push_back("..." + tokens[index++].value);
                    } else {
                        names.push_back(tokens[index++].value);
                    }
                    if (index < sz && tokens[index].type == TOKEN_COMMA) index++;
                }
                if (index < sz) index++; // ']'
                JSValue rhs;
                if (index < sz && tokens[index].type == TOKEN_ASSIGN) {
                    index++;
                    rhs = evaluateExpressionTree(tokens, index, env, 0);
                }
                for (size_t i = 0; i < names.size(); ++i) {
                    if (names[i].empty()) continue;
                    if (names[i].rfind("...", 0) == 0) {
                        std::string rest = names[i].substr(3);
                        std::vector<JSValue> restArr;
                        if (rhs.type == JSValue::VAL_ARRAY)
                            for (size_t j = i; j < rhs.arrVal.size(); ++j)
                                restArr.push_back(rhs.arrVal[j]);
                        env->assign(rest, JSValue(restArr));
                    } else {
                        JSValue v;
                        if (rhs.type == JSValue::VAL_ARRAY && i < rhs.arrVal.size()) v = rhs.arrVal[i];
                        env->assign(names[i], v);
                    }
                }
            } else if (tokens[index].type == TOKEN_LBRACE) {
                index++;
                std::vector<std::pair<std::string,std::string>> pairs; 
                while (index < sz && tokens[index].type != TOKEN_RBRACE) {
                    std::string key = tokens[index++].value;
                    std::string local = key;
                    if (index < sz && tokens[index].type == TOKEN_COLON) {
                        index++;
                        local = tokens[index++].value;
                    }
                    pairs.push_back({key, local});
                    if (index < sz && tokens[index].type == TOKEN_COMMA) index++;
                }
                if (index < sz) index++; // '}'
                JSValue rhs;
                if (index < sz && tokens[index].type == TOKEN_ASSIGN) {
                    index++;
                    rhs = evaluateExpressionTree(tokens, index, env, 0);
                }
                for (auto& p : pairs) {
                    JSValue v;
                    if (rhs.type == JSValue::VAL_OBJECT) {
                        auto it = rhs.objVal.find(p.first);
                        if (it != rhs.objVal.end()) v = it->second;
                    }
                    env->assign(p.second, v);
                }
            } else {
                varName = tokens[index++].value;
                JSValue val;
                if (index < sz && tokens[index].type == TOKEN_ASSIGN) {
                    index++;
                    val = evaluateExpressionTree(tokens, index, env, 0);
                }
                env->assign(varName, val);
            }

            if (index < sz && tokens[index].type == TOKEN_COMMA) { index++; continue; }
            break;
        }
        if (index < sz && tokens[index].type == TOKEN_SEMICOLON) index++;
        return;
    }

    // ── Function declaration ─────────────────────
    if (cur.type == TOKEN_FUNCTION) {
        index++;
        std::string funcName = tokens[index++].value;
        index++; // '('
        std::vector<std::string> params;
        while (index < sz && tokens[index].type != TOKEN_RPAREN) {
            if (tokens[index].type == TOKEN_SPREAD) {
                index++;
                params.push_back("..." + tokens[index++].value);
            } else {
                params.push_back(tokens[index++].value);
            }
            if (index < sz && tokens[index].type == TOKEN_COMMA) index++;
        }
        if (index < sz) index++; // ')'
        if (index < sz) index++; // '{'
        std::string body;
        int depth = 1;
        while (depth > 0 && index < sz) {
            if (tokens[index].type == TOKEN_LBRACE) depth++;
            if (tokens[index].type == TOKEN_RBRACE) depth--;
            if (depth > 0) body += tokens[index].value + " ";
            index++;
        }
        JSValue fn; fn.type = JSValue::VAL_FUNCTION; fn.params = params; fn.bodySrc = body;
        env->assign(funcName, fn);
        return;
    }

    // ── return ───────────────────────────────────
    if (cur.type == TOKEN_RETURN) {
        index++;
        JSValue val;
        if (index < sz && tokens[index].type != TOKEN_SEMICOLON &&
            tokens[index].type != TOKEN_RBRACE && tokens[index].type != TOKEN_EOF)
            val = evaluateExpressionTree(tokens, index, env, 0);
        if (index < sz && tokens[index].type == TOKEN_SEMICOLON) index++;
        throw ReturnException{val};
    }

    // ── break ────────────────────────────────────
    if (cur.type == TOKEN_BREAK) {
        index++;
        if (index < sz && tokens[index].type == TOKEN_SEMICOLON) index++;
        throw BreakException{};
    }

    // ── continue ─────────────────────────────────
    if (cur.type == TOKEN_CONTINUE) {
        index++;
        if (index < sz && tokens[index].type == TOKEN_SEMICOLON) index++;
        throw ContinueException{};
    }

    // ── console.log ──────────────────────────────
    if (cur.type == TOKEN_CONSOLE_LOG) {
        index++;
        if (index < sz && tokens[index].type == TOKEN_LPAREN) index++;
        bool first = true;
        while (index < sz && tokens[index].type != TOKEN_RPAREN && tokens[index].type != TOKEN_EOF) {
            if (!first) std::cout << " ";
            JSValue v = evaluateExpressionTree(tokens, index, env, 0);
            v.print();
            first = false;
            if (index < sz && tokens[index].type == TOKEN_COMMA) index++;
        }
        if (index < sz && tokens[index].type == TOKEN_RPAREN) index++;
        if (index < sz && tokens[index].type == TOKEN_SEMICOLON) index++;
        std::cout << "\n";
        return;
    }

    // ── if / else if / else ──────────────────────
    if (cur.type == TOKEN_IF) {
        index++;
        if (index < sz && tokens[index].type == TOKEN_LPAREN) index++;
        JSValue cond = evaluateExpressionTree(tokens, index, env, 0);
        if (index < sz && tokens[index].type == TOKEN_RPAREN) index++;

        if (cond.isTruthy()) {
            execBlock(tokens, index, env);
            while (index < sz && tokens[index].type == TOKEN_ELSE) {
                index++;
                if (index < sz && tokens[index].type == TOKEN_IF) {
                    index++; 
                    if (index < sz) index++; 
                    int d = 1;
                    while (index < sz && d > 0) {
                        if (tokens[index].type == TOKEN_LPAREN) d++;
                        if (tokens[index].type == TOKEN_RPAREN) d--;
                        index++;
                    }
                    skipBlock(tokens, index);
                } else {
                    skipBlock(tokens, index);
                    break;
                }
            }
        } else {
            skipBlock(tokens, index);
            if (index < sz && tokens[index].type == TOKEN_ELSE) {
                index++;
                if (index < sz && tokens[index].type == TOKEN_IF) {
                    processExecutionBlock(tokens, index, env);
                } else {
                    execBlock(tokens, index, env);
                }
            }
        }
        return;
    }

    // ── while ────────────────────────────────────
    if (cur.type == TOKEN_WHILE) {
        index++;
        if (index < sz && tokens[index].type == TOKEN_LPAREN) index++;
        size_t condStart = index;
        {
            int d = 1;
            while (index < sz && d > 0) {
                if (tokens[index].type == TOKEN_LPAREN) d++;
                if (tokens[index].type == TOKEN_RPAREN) d--;
                index++;
            }
        }
        size_t bodyStart = index;
        size_t bodyEnd;
        {
            size_t tmp = index;
            skipBlock(tokens, tmp);
            bodyEnd = tmp;
        }

        try {
            while (true) {
                size_t ci = condStart;
                JSValue cond = evaluateExpressionTree(tokens, ci, env, 0);
                if (!cond.isTruthy()) break;
                auto loopEnv = std::make_shared<Environment>(env);
                size_t bi = bodyStart;
                try {
                    execBlock(tokens, bi, loopEnv);
                } catch (ContinueException&) {}
            }
        } catch (BreakException&) {}

        index = bodyEnd;
        return;
    }

    // ── do...while ───────────────────────────────
    if (cur.type == TOKEN_DO) {
        index++;
        size_t bodyStart = index;
        {
            size_t tmp = index;
            skipBlock(tokens, tmp);
            index = tmp;
        }
        size_t bodyEnd = index; 

        if (index < sz && tokens[index].type == TOKEN_WHILE) index++;
        if (index < sz && tokens[index].type == TOKEN_LPAREN) index++;
        size_t condStart = index;
        {
            int d = 1;
            while (index < sz && d > 0) {
                if (tokens[index].type == TOKEN_LPAREN) d++;
                if (tokens[index].type == TOKEN_RPAREN) d--;
                index++;
            }
        }
        if (index < sz && tokens[index].type == TOKEN_SEMICOLON) index++;

        try {
            while (true) {
                auto loopEnv = std::make_shared<Environment>(env);
                size_t bi = bodyStart;
                try {
                    execBlock(tokens, bi, loopEnv);
                } catch (ContinueException&) {}
                size_t ci = condStart;
                JSValue cond = evaluateExpressionTree(tokens, ci, env, 0);
                if (!cond.isTruthy()) break;
            }
        } catch (BreakException&) {}
        return;
    }

    // ── for ──────────────────────────────────────
    if (cur.type == TOKEN_FOR) {
        index++;
        if (index < sz && tokens[index].type == TOKEN_LPAREN) index++;

        auto forEnv = std::make_shared<Environment>(env);

        // Check for for...of / for...in
        {
            size_t peek = index;
            if (peek < sz && (tokens[peek].type == TOKEN_LET || tokens[peek].type == TOKEN_CONST)) peek++;
            if (peek < sz && tokens[peek].type == TOKEN_IDENTIFIER) {
                std::string maybeVar = tokens[peek].value;
                peek++;
                if (peek < sz && tokens[peek].type == TOKEN_IDENTIFIER && tokens[peek].value == "of") {
                    index = peek + 1; 
                    JSValue iterable = evaluateExpressionTree(tokens, index, env, 0);
                    if (index < sz && tokens[index].type == TOKEN_RPAREN) index++;
                    size_t bodyStart = index;
                    size_t bodyEnd;
                    { size_t tmp = bodyStart; skipBlock(tokens, tmp); bodyEnd = tmp; }

                    std::vector<JSValue> items;
                    if (iterable.type == JSValue::VAL_ARRAY) items = iterable.arrVal;
                    else if (iterable.type == JSValue::VAL_STRING) {
                        for (char ch : iterable.strVal) items.push_back(JSValue(std::string(1,ch)));
                    }
                    try {
                        for (auto& item : items) {
                            auto loopEnv = std::make_shared<Environment>(env);
                            loopEnv->assign(maybeVar, item);
                            size_t bi = bodyStart;
                            try { execBlock(tokens, bi, loopEnv); }
                            catch (ContinueException&) {}
                        }
                    } catch (BreakException&) {}
                    index = bodyEnd;
                    return;
                }
                if (peek < sz && tokens[peek].type == TOKEN_IDENTIFIER && tokens[peek].value == "in") {
                    index = peek + 1;
                    JSValue iterable = evaluateExpressionTree(tokens, index, env, 0);
                    if (index < sz && tokens[index].type == TOKEN_RPAREN) index++;
                    size_t bodyStart = index;
                    size_t bodyEnd;
                    { size_t tmp = bodyStart; skipBlock(tokens, tmp); bodyEnd = tmp; }
                    try {
                        if (iterable.type == JSValue::VAL_OBJECT) {
                            for (auto& kv : iterable.objVal) {
                                auto loopEnv = std::make_shared<Environment>(env);
                                loopEnv->assign(maybeVar, JSValue(kv.first));
                                size_t bi = bodyStart;
                                try { execBlock(tokens, bi, loopEnv); }
                                catch (ContinueException&) {}
                            }
                        } else if (iterable.type == JSValue::VAL_ARRAY) {
                            for (size_t i = 0; i < iterable.arrVal.size(); ++i) {
                                auto loopEnv = std::make_shared<Environment>(env);
                                loopEnv->assign(maybeVar, JSValue(std::to_string(i)));
                                size_t bi = bodyStart;
                                try { execBlock(tokens, bi, loopEnv); }
                                catch (ContinueException&) {}
                            }
                        }
                    } catch (BreakException&) {}
                    index = bodyEnd;
                    return;
                }
            }
        }

        // Classic for (init; cond; incr)
        if (index < sz && tokens[index].type != TOKEN_SEMICOLON)
            processExecutionBlock(tokens, index, forEnv);
        if (index < sz && tokens[index].type == TOKEN_SEMICOLON) index++;

        size_t condStart = index;
        size_t condEnd = condStart;
        {
            int d = 0;
            while (condEnd < sz) {
                if (tokens[condEnd].type == TOKEN_LPAREN) d++;
                if (tokens[condEnd].type == TOKEN_RPAREN) d--;
                if (tokens[condEnd].type == TOKEN_SEMICOLON && d == 0) break;
                condEnd++;
            }
        }
        index = condEnd;
        if (index < sz && tokens[index].type == TOKEN_SEMICOLON) index++;

        size_t incrStart = index;
        size_t incrEnd = incrStart;
        {
            int d = 0;
            while (incrEnd < sz) {
                if (tokens[incrEnd].type == TOKEN_LPAREN) d++;
                else if (tokens[incrEnd].type == TOKEN_RPAREN) {
                    if (d == 0) break;
                    d--;
                }
                incrEnd++;
            }
        }
        index = incrEnd;
        if (index < sz && tokens[index].type == TOKEN_RPAREN) index++;

        size_t bodyStart = index;
        size_t bodyEnd;
        { size_t tmp = bodyStart; skipBlock(tokens, tmp); bodyEnd = tmp; }

        try {
            while (true) {
                if (condStart < condEnd) {
                    size_t ci = condStart;
                    JSValue cond = evaluateExpressionTree(tokens, ci, forEnv, 0);
                    if (!cond.isTruthy()) break;
                }
                auto loopEnv = std::make_shared<Environment>(forEnv);
                size_t bi = bodyStart;
                try { execBlock(tokens, bi, loopEnv); }
                catch (ContinueException&) {}

                if (incrStart < incrEnd) {
    size_t ii = incrStart;
    // Handle assignment in increment (e.g. i = i + 1)
    if (ii < incrEnd && tokens[ii].type == TOKEN_IDENTIFIER) {
        size_t peek = ii + 1;
        if (peek < incrEnd && tokens[peek].type == TOKEN_ASSIGN) {
            std::string varName = tokens[ii].value;
            ii += 2; // skip name and '='
            JSValue val = evaluateExpressionTree(tokens, ii, forEnv, 0);
            forEnv->update(varName, val);
        } else {
            evaluateExpressionTree(tokens, ii, forEnv, 0);
        }
    } else {
        evaluateExpressionTree(tokens, ii, forEnv, 0);
    }
}
            }
        } catch (BreakException&) {}

        index = bodyEnd;
        return;
    }

    // ── switch ───────────────────────────────────
    if (cur.type == TOKEN_SWITCH) {
        index++;
        if (index < sz && tokens[index].type == TOKEN_LPAREN) index++;
        JSValue switchVal = evaluateExpressionTree(tokens, index, env, 0);
        if (index < sz && tokens[index].type == TOKEN_RPAREN) index++;
        if (index < sz && tokens[index].type == TOKEN_LBRACE) index++;

        bool matched = false;

        try {
            while (index < sz && tokens[index].type != TOKEN_RBRACE && tokens[index].type != TOKEN_EOF) {
                if (tokens[index].type == TOKEN_CASE) {
                    index++;
                    JSValue caseVal = evaluateExpressionTree(tokens, index, env, 0);
                    if (index < sz && tokens[index].type == TOKEN_COLON) index++;
                    if (!matched && switchVal.strictEquals(caseVal)) matched = true;
                    if (matched) {
                        while (index < sz &&
                               tokens[index].type != TOKEN_CASE &&
                               tokens[index].type != TOKEN_DEFAULT &&
                               tokens[index].type != TOKEN_RBRACE)
                            processExecutionBlock(tokens, index, env);
                    } else {
                        while (index < sz &&
                               tokens[index].type != TOKEN_CASE &&
                               tokens[index].type != TOKEN_DEFAULT &&
                               tokens[index].type != TOKEN_RBRACE)
                            index++;
                    }
                } else if (tokens[index].type == TOKEN_DEFAULT) {
                    index++;
                    if (index < sz && tokens[index].type == TOKEN_COLON) index++;
                    if (!matched) matched = true;
                    if (matched) {
                        while (index < sz &&
                               tokens[index].type != TOKEN_CASE &&
                               tokens[index].type != TOKEN_DEFAULT &&
                               tokens[index].type != TOKEN_RBRACE)
                            processExecutionBlock(tokens, index, env);
                    }
                } else {
                    index++;
                }
            }
        } catch (BreakException&) {
            while (index < sz && tokens[index].type != TOKEN_RBRACE) index++;
        }
        if (index < sz && tokens[index].type == TOKEN_RBRACE) index++;
        return;
    }

    // ── Expression statement ──────────────────────
    {
        if (cur.type == TOKEN_IDENTIFIER) {
            std::string name = cur.value;

            // obj.prop = val
            if (index < sz && tokens[index].type == TOKEN_DOT &&
                index + 2 < sz && (tokens[index+2].type == TOKEN_ASSIGN ||
                                   tokens[index+2].type == TOKEN_PLUS_ASSIGN ||
                                   tokens[index+2].type == TOKEN_MINUS_ASSIGN ||
                                   tokens[index+2].type == TOKEN_STAR_ASSIGN ||
                                   tokens[index+2].type == TOKEN_SLASH_ASSIGN ||
                                   tokens[index+2].type == TOKEN_MOD_ASSIGN)) {
                index++; // '.'
                std::string prop = tokens[index++].value;
                TokenType opType = tokens[index++].type;
                JSValue rhs = evaluateExpressionTree(tokens, index, env, 0);
                JSValue obj = env->get(name);
                JSValue oldVal = obj.objVal.count(prop) ? obj.objVal[prop] : JSValue();
                switch (opType) {
                    case TOKEN_ASSIGN:       obj.objVal[prop] = rhs; break;
                    case TOKEN_PLUS_ASSIGN:  obj.objVal[prop] = JSValue(oldVal.coerceToNumber() + rhs.coerceToNumber()); break;
                    case TOKEN_MINUS_ASSIGN: obj.objVal[prop] = JSValue(oldVal.coerceToNumber() - rhs.coerceToNumber()); break;
                    case TOKEN_STAR_ASSIGN:  obj.objVal[prop] = JSValue(oldVal.coerceToNumber() * rhs.coerceToNumber()); break;
                    case TOKEN_SLASH_ASSIGN: obj.objVal[prop] = JSValue(oldVal.coerceToNumber() / rhs.coerceToNumber()); break;
                    case TOKEN_MOD_ASSIGN:   obj.objVal[prop] = JSValue(std::fmod(oldVal.coerceToNumber(), rhs.coerceToNumber())); break;
                    default: break;
                }
                env->update(name, obj);
                if (index < sz && tokens[index].type == TOKEN_SEMICOLON) index++;
                return;
            }

            // arr[key] = val
            if (index < sz && tokens[index].type == TOKEN_LBRACKET) {
                size_t saved = index;
                index++; // '['
                JSValue key = evaluateExpressionTree(tokens, index, env, 0);
                if (index < sz && tokens[index].type == TOKEN_RBRACKET) index++;

                if (index < sz && (tokens[index].type == TOKEN_ASSIGN ||
                                   tokens[index].type == TOKEN_PLUS_ASSIGN ||
                                   tokens[index].type == TOKEN_MINUS_ASSIGN)) {
                    TokenType opType = tokens[index++].type;
                    JSValue rhs = evaluateExpressionTree(tokens, index, env, 0);
                    JSValue container = env->get(name);
                    if (container.type == JSValue::VAL_ARRAY) {
                        int ki = (int)key.coerceToNumber();
                        while (ki >= (int)container.arrVal.size())
                            container.arrVal.push_back(JSValue());
                        JSValue old = container.arrVal[ki];
                        if (opType == TOKEN_ASSIGN) container.arrVal[ki] = rhs;
                        else if (opType == TOKEN_PLUS_ASSIGN)  container.arrVal[ki] = JSValue(old.coerceToNumber() + rhs.coerceToNumber());
                        else if (opType == TOKEN_MINUS_ASSIGN) container.arrVal[ki] = JSValue(old.coerceToNumber() - rhs.coerceToNumber());
                    } else if (container.type == JSValue::VAL_OBJECT) {
                        container.objVal[key.coerceToString()] = rhs;
                    }
                    env->update(name, container);
                    if (index < sz && tokens[index].type == TOKEN_SEMICOLON) index++;
                    return;
                }
                index = saved;
            }

            // Simple assignment: name op= rhs
            if (index < sz && tokens[index].type >= TOKEN_ASSIGN &&
                tokens[index].type <= TOKEN_MOD_ASSIGN) {
                TokenType opType = tokens[index++].type;
                JSValue rhs = evaluateExpressionTree(tokens, index, env, 0);
                JSValue oldVal = env->get(name);
                JSValue newVal;
                switch (opType) {
                    case TOKEN_ASSIGN:       newVal = rhs; break;
                    case TOKEN_PLUS_ASSIGN:
                        if (oldVal.type == JSValue::VAL_STRING || rhs.type == JSValue::VAL_STRING)
                            newVal = JSValue(oldVal.coerceToString() + rhs.coerceToString());
                        else
                            newVal = JSValue(oldVal.coerceToNumber() + rhs.coerceToNumber());
                        break;
                    case TOKEN_MINUS_ASSIGN: newVal = JSValue(oldVal.coerceToNumber() - rhs.coerceToNumber()); break;
                    case TOKEN_STAR_ASSIGN:  newVal = JSValue(oldVal.coerceToNumber() * rhs.coerceToNumber()); break;
                    case TOKEN_SLASH_ASSIGN: newVal = JSValue(oldVal.coerceToNumber() / rhs.coerceToNumber()); break;
                    case TOKEN_MOD_ASSIGN:   newVal = JSValue(std::fmod(oldVal.coerceToNumber(), rhs.coerceToNumber())); break;
                    default: newVal = rhs; break;
                }
                env->update(name, newVal);
                if (index < sz && tokens[index].type == TOKEN_SEMICOLON) index++;
                return;
            }
        }

        index--; 
        evaluateExpressionTree(tokens, index, env, 0);
        if (index < sz && tokens[index].type == TOKEN_SEMICOLON) index++;
        return;
    }
}

// ─────────────────────────────────────────────
//  Entry point
// ─────────────────────────────────────────────
void runRealEngine(const std::string& code) {
    Lexer lexer(code);
    std::vector<Token> tokens = lexer.tokenize();
    auto globalEnv = std::make_shared<Environment>();
    size_t idx = 0;
    try {
        while (idx < tokens.size() && tokens[idx].type != TOKEN_EOF)
            processExecutionBlock(tokens, idx, globalEnv);
    } catch (ReturnException&) {
        // top-level return: ignore
    }
}