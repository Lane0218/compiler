// Common.h
#pragma once
#include <stdexcept>
#include <string>

class SemanticError : public std::runtime_error {
public:
    explicit SemanticError(const std::string& msg): std::runtime_error(msg) {}
};