#include "interpreter.h"
#include <iostream>
#include <sstream>
#include <fstream>
#include <cstdlib>
#include <ctime>

int main(int argc, char* argv[]) {
    std::srand((unsigned)std::time(nullptr));
    std::ios_base::sync_with_stdio(false);
    std::cin.tie(NULL);

    std::string code;

    if (argc > 1) {
        std::ifstream file(argv[1]);
        if (!file.is_open()) {
            std::cerr << "Error opening file: " << argv[1] << std::endl;
            return 1;
        }
        std::ostringstream buf;
        buf << file.rdbuf();
        code = buf.str();
    } else {
        std::ostringstream buf;
        buf << std::cin.rdbuf();
        code = buf.str();
    }

    runRealEngine(code);
    return 0;
}