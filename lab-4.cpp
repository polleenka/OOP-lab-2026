#include <iostream>
#include <string>
#include <cstring>
#include <cmath>
#include <cfloat>
#include <cstdlib>
#include <sstream>
#include <functional>

using namespace std;

class Exception {
protected:
    string message;
    int errorCode;

public:
    Exception(const string& msg, int code) : message(msg), errorCode(code) {}

    Exception(const Exception& other) : message(other.message), errorCode(other.errorCode) {}

    Exception& operator=(const Exception& other) {
        if (this != &other) {
            message = other.message;
            errorCode = other.errorCode;
        }
        return *this;
    }

    virtual ~Exception() noexcept = default;

    string getMessage() const {
        return message;
    }

    int getErrorCode() const {
        return errorCode;
    }

    virtual string getInfo() const {
        ostringstream oss;
        oss << "[Error " << errorCode << "] " << message;
        return oss.str();
    }
};

class StringConversionException : public Exception {
private:
    string invalidInput;

public:
    StringConversionException(const string& input, const string& details)
        : Exception("String conversion error: " + details, 101), invalidInput(input) {}

    StringConversionException(const StringConversionException& other)
        : Exception(other), invalidInput(other.invalidInput) {}

    StringConversionException& operator=(const StringConversionException& other) {
        if (this != &other) {
            Exception::operator=(other);
            invalidInput = other.invalidInput;
        }
        return *this;
    }

    string getInvalidInput() const {
        return invalidInput;
    }

    string getInfo() const override {
        return Exception::getInfo() + " | Input: \"" + invalidInput + "\"";
    }
};

class IndexOutOfRangeException : public Exception {
private:
    int index;
    int maxIndex;

public:
    IndexOutOfRangeException(int idx, int maxIdx)
        : Exception("Index out of range", 102), index(idx), maxIndex(maxIdx) {}

    IndexOutOfRangeException(const IndexOutOfRangeException& other)
        : Exception(other), index(other.index), maxIndex(other.maxIndex) {}

    IndexOutOfRangeException& operator=(const IndexOutOfRangeException& other) {
        if (this != &other) {
            Exception::operator=(other);
            index = other.index;
            maxIndex = other.maxIndex;
        }
        return *this;
    }

    int getIndex() const {
        return index;
    }

    int getMaxIndex() const {
        return maxIndex;
    }

    string getInfo() const override {
        ostringstream oss;
        oss << Exception::getInfo() << " | Requested: " << index << ", Valid range: [0, " << maxIndex << "]";
        return oss.str();
    }
};

class DivisionByZeroException : public Exception {
private:
    string dividend;

public:
    DivisionByZeroException(const string& dividendStr)
        : Exception("Division by zero polynomial", 103), dividend(dividendStr) {}

    DivisionByZeroException(const DivisionByZeroException& other)
        : Exception(other), dividend(other.dividend) {}

    DivisionByZeroException& operator=(const DivisionByZeroException& other) {
        if (this != &other) {
            Exception::operator=(other);
            dividend = other.dividend;
        }
        return *this;
    }

    string getDividend() const {
        return dividend;
    }

    string getInfo() const override {
        return Exception::getInfo() + " | Dividend: " + dividend;
    }
};

class OverflowException : public Exception {
private:
    string operation;

public:
    OverflowException(const string& op)
        : Exception("Arithmetic overflow", 104), operation(op) {}

    OverflowException(const OverflowException& other)
        : Exception(other), operation(other.operation) {}

    OverflowException& operator=(const OverflowException& other) {
        if (this != &other) {
            Exception::operator=(other);
            operation = other.operation;
        }
        return *this;
    }

    string getOperation() const {
        return operation;
    }

    string getInfo() const override {
        return Exception::getInfo() + " | Operation: " + operation;
    }
};

class Polynomial {
private:
    double* coeffs;
    int degree;

    void normalize() {
        while (degree > 0 && fabs(coeffs[degree]) < 1e-12) {
            --degree;
        }
        double* shrunk = new double[degree + 1];
        for (int i = 0; i <= degree; ++i) {
            shrunk[i] = (fabs(coeffs[i]) < 1e-12) ? 0.0 : coeffs[i];
        }
        delete[] coeffs;
        coeffs = shrunk;
    }

    static bool overflowAdd(double a, double b) {
        return (b > 0.0 && a > DBL_MAX - b) || (b < 0.0 && a < -DBL_MAX - b);
    }

    static bool overflowSub(double a, double b) {
        return (b < 0.0 && a > DBL_MAX + b) || (b > 0.0 && a < -DBL_MAX + b);
    }

    bool isZero() const {
        return degree == 0 && fabs(coeffs[0]) < 1e-12;
    }

public:
    Polynomial() : coeffs(new double[1]{0.0}), degree(0) {}

    Polynomial(double value) : coeffs(new double[1]{value}), degree(0) {
        normalize();
    }

    Polynomial(int value) : coeffs(new double[1]{static_cast<double>(value)}), degree(0) {
        normalize();
    }

    Polynomial(const double* coefficients, int deg) : coeffs(nullptr), degree(0) {
        if (coefficients == nullptr || deg < 0) {
            throw Exception("Invalid polynomial initialization parameters", 100);
        }
        degree = deg;
        coeffs = new double[degree + 1];
        for (int i = 0; i <= degree; ++i) {
            coeffs[i] = coefficients[i];
        }
        normalize();
    }

    Polynomial(const char* str) : coeffs(nullptr), degree(0) {
        if (str == nullptr) {
            throw StringConversionException("nullptr", "Null pointer provided");
        }
        string raw(str);
        string clean;
        for (char ch : raw) {
            if (ch != ' ' && ch != '\t') {
                clean += ch;
            }
        }
        if (clean.empty()) {
            throw StringConversionException(raw, "Empty string");
        }

        int maxExp = 0;
        size_t pos = 0;
        while (pos < clean.size()) {
            size_t start = pos;
            if (clean[pos] == '+' || clean[pos] == '-') {
                ++pos;
            }
            if (pos >= clean.size() || clean[pos] == '+' || clean[pos] == '-') {
                throw StringConversionException(raw, "Invalid sign sequence");
            }
            while (pos < clean.size()) {
                if ((clean[pos] == '+' || clean[pos] == '-') && clean[pos - 1] != '^' && clean[pos - 1] != 'e' && clean[pos - 1] != 'E') {
                    break;
                }
                ++pos;
            }
            string term = clean.substr(start, pos - start);
            size_t xPos = term.find('x');
            if (xPos == string::npos) {
                xPos = term.find('X');
            }
            int exp = 0;
            if (xPos == string::npos) {
                char* endPtr = nullptr;
                strtod(term.c_str(), &endPtr);
                if (endPtr != term.c_str() + term.size()) {
                    throw StringConversionException(raw, "Invalid numeric term");
                }
                exp = 0;
            } else {
                string cPart = term.substr(0, xPos);
                if (!cPart.empty() && cPart != "+" && cPart != "-") {
                    if (cPart.back() == '*') {
                        cPart.pop_back();
                    }
                    if (cPart.empty() || cPart == "+" || cPart == "-") {
                        throw StringConversionException(raw, "Invalid coefficient");
                    }
                    char* endPtr = nullptr;
                    strtod(cPart.c_str(), &endPtr);
                    if (endPtr != cPart.c_str() + cPart.size()) {
                        throw StringConversionException(raw, "Malformed coefficient");
                    }
                }
                string ePart = term.substr(xPos + 1);
                if (ePart.empty()) {
                    exp = 1;
                } else {
                    if (ePart[0] != '^' || ePart.size() == 1) {
                        throw StringConversionException(raw, "Invalid exponent syntax");
                    }
                    char* endPtr = nullptr;
                    long parsedExp = strtol(ePart.c_str() + 1, &endPtr, 10);
                    if (endPtr != ePart.c_str() + ePart.size() || parsedExp < 0) {
                        throw StringConversionException(raw, "Exponent must be a non-negative integer");
                    }
                    exp = static_cast<int>(parsedExp);
                }
            }
            if (exp > maxExp) {
                maxExp = exp;
            }
        }

        double* parsed = new double[maxExp + 1];
        for (int i = 0; i <= maxExp; ++i) {
            parsed[i] = 0.0;
        }

        try {
            pos = 0;
            while (pos < clean.size()) {
                size_t start = pos;
                if (clean[pos] == '+' || clean[pos] == '-') {
                    ++pos;
                }
                while (pos < clean.size()) {
                    if ((clean[pos] == '+' || clean[pos] == '-') && clean[pos - 1] != '^' && clean[pos - 1] != 'e' && clean[pos - 1] != 'E') {
                        break;
                    }
                    ++pos;
                }
                string term = clean.substr(start, pos - start);
                size_t xPos = term.find('x');
                if (xPos == string::npos) {
                    xPos = term.find('X');
                }
                double coef = 0.0;
                int exp = 0;
                if (xPos == string::npos) {
                    coef = strtod(term.c_str(), nullptr);
                    exp = 0;
                } else {
                    string cPart = term.substr(0, xPos);
                    if (cPart.empty() || cPart == "+") {
                        coef = 1.0;
                    } else if (cPart == "-") {
                        coef = -1.0;
                    } else {
                        if (cPart.back() == '*') {
                            cPart.pop_back();
                        }
                        coef = strtod(cPart.c_str(), nullptr);
                    }
                    string ePart = term.substr(xPos + 1);
                    exp = ePart.empty() ? 1 : static_cast<int>(strtol(ePart.c_str() + 1, nullptr, 10));
                }
                if (overflowAdd(parsed[exp], coef)) {
                    throw OverflowException("string parsing");
                }
                parsed[exp] += coef;
            }
        } catch (...) {
            delete[] parsed;
            throw;
        }

        coeffs = parsed;
        degree = maxExp;
        normalize();
    }

    Polynomial(const Polynomial& other) : degree(other.degree) {
        coeffs = new double[degree + 1];
        for (int i = 0; i <= degree; ++i) {
            coeffs[i] = other.coeffs[i];
        }
    }

    Polynomial(Polynomial&& other) noexcept : coeffs(other.coeffs), degree(other.degree) {
        other.coeffs = new double[1]{0.0};
        other.degree = 0;
    }

    ~Polynomial() noexcept {
        delete[] coeffs;
    }

    Polynomial& operator=(const Polynomial& other) {
        if (this != &other) {
            double* newCoeffs = new double[other.degree + 1];
            for (int i = 0; i <= other.degree; ++i) {
                newCoeffs[i] = other.coeffs[i];
            }
            delete[] coeffs;
            coeffs = newCoeffs;
            degree = other.degree;
        }
        return *this;
    }

    Polynomial& operator=(Polynomial&& other) noexcept {
        if (this != &other) {
            delete[] coeffs;
            coeffs = other.coeffs;
            degree = other.degree;
            other.coeffs = new double[1]{0.0};
            other.degree = 0;
        }
        return *this;
    }

    double& operator[](int index) {
        if (index < 0 || index > degree) {
            throw IndexOutOfRangeException(index, degree);
        }
        return coeffs[index];
    }

    const double& operator[](int index) const {
        if (index < 0 || index > degree) {
            throw IndexOutOfRangeException(index, degree);
        }
        return coeffs[index];
    }

    int getDegree() const {
        return degree;
    }

    double coeffSum() const {
        double sum = 0.0;
        for (int i = 0; i <= degree; ++i) {
            sum += coeffs[i];
        }
        return sum;
    }

    string toString() const {
        if (isZero()) {
            return "0*x^0";
        }
        ostringstream oss;
        bool first = true;
        for (int i = degree; i >= 0; --i) {
            if (fabs(coeffs[i]) < 1e-12) {
                continue;
            }
            if (!first && coeffs[i] > 0.0) {
                oss << "+";
            }
            oss << coeffs[i] << "*x^" << i;
            first = false;
        }
        return oss.str();
    }

    Polynomial& operator+=(const Polynomial& rhs) {
        int maxDeg = (degree > rhs.degree) ? degree : rhs.degree;
        double* res = new double[maxDeg + 1];
        for (int i = 0; i <= maxDeg; ++i) {
            double a = (i <= degree) ? coeffs[i] : 0.0;
            double b = (i <= rhs.degree) ? rhs.coeffs[i] : 0.0;
            if (overflowAdd(a, b)) {
                delete[] res;
                throw OverflowException("+");
            }
            res[i] = a + b;
        }
        delete[] coeffs;
        coeffs = res;
        degree = maxDeg;
        normalize();
        return *this;
    }

    Polynomial& operator-=(const Polynomial& rhs) {
        int maxDeg = (degree > rhs.degree) ? degree : rhs.degree;
        double* res = new double[maxDeg + 1];
        for (int i = 0; i <= maxDeg; ++i) {
            double a = (i <= degree) ? coeffs[i] : 0.0;
            double b = (i <= rhs.degree) ? rhs.coeffs[i] : 0.0;
            if (overflowSub(a, b)) {
                delete[] res;
                throw OverflowException("-");
            }
            res[i] = a - b;
        }
        delete[] coeffs;
        coeffs = res;
        degree = maxDeg;
        normalize();
        return *this;
    }

    Polynomial& operator*=(const Polynomial& rhs) {
        int newDeg = degree + rhs.degree;
        double* res = new double[newDeg + 1];
        for (int i = 0; i <= newDeg; ++i) {
            res[i] = 0.0;
        }
        for (int i = 0; i <= degree; ++i) {
            for (int j = 0; j <= rhs.degree; ++j) {
                res[i + j] += coeffs[i] * rhs.coeffs[j];
            }
        }
        delete[] coeffs;
        coeffs = res;
        degree = newDeg;
        normalize();
        return *this;
    }

    Polynomial& operator/=(const Polynomial& rhs) {
        if (rhs.isZero()) {
            throw DivisionByZeroException(toString());
        }
        if (degree < rhs.degree) {
            delete[] coeffs;
            coeffs = new double[1]{0.0};
            degree = 0;
            return *this;
        }
        int qDeg = degree - rhs.degree;
        double* q = new double[qDeg + 1];
        for (int i = 0; i <= qDeg; ++i) {
            q[i] = 0.0;
        }
        double* rem = new double[degree + 1];
        for (int i = 0; i <= degree; ++i) {
            rem[i] = coeffs[i];
        }
        for (int i = qDeg; i >= 0; --i) {
            double factor = rem[i + rhs.degree] / rhs.coeffs[rhs.degree];
            q[i] = factor;
            for (int j = 0; j <= rhs.degree; ++j) {
                rem[i + j] -= factor * rhs.coeffs[j];
            }
        }
        delete[] rem;
        delete[] coeffs;
        coeffs = q;
        degree = qDeg;
        normalize();
        return *this;
    }

    friend Polynomial operator+(const Polynomial& lhs, const Polynomial& rhs) {
        Polynomial res(lhs);
        res += rhs;
        return res;
    }

    friend Polynomial operator-(const Polynomial& lhs, const Polynomial& rhs) {
        Polynomial res(lhs);
        res -= rhs;
        return res;
    }

    friend Polynomial operator*(const Polynomial& lhs, const Polynomial& rhs) {
        Polynomial res(lhs);
        res *= rhs;
        return res;
    }

    friend Polynomial operator/(const Polynomial& lhs, const Polynomial& rhs) {
        Polynomial res(lhs);
        res /= rhs;
        return res;
    }

    bool operator==(const Polynomial& rhs) const {
        if (degree != rhs.degree) {
            return false;
        }
        for (int i = 0; i <= degree; ++i) {
            if (fabs(coeffs[i] - rhs.coeffs[i]) > 1e-9) {
                return false;
            }
        }
        return true;
    }

    bool operator!=(const Polynomial& rhs) const {
        return !(*this == rhs);
    }

    bool operator<(const Polynomial& rhs) const {
        return coeffSum() < rhs.coeffSum();
    }

    bool operator>(const Polynomial& rhs) const {
        return coeffSum() > rhs.coeffSum();
    }

    bool operator<=(const Polynomial& rhs) const {
        return coeffSum() <= rhs.coeffSum();
    }

    bool operator>=(const Polynomial& rhs) const {
        return coeffSum() >= rhs.coeffSum();
    }
};

class Finally {
private:
    function<void()> action;

public:
    explicit Finally(function<void()> fn) : action(move(fn)) {}

    ~Finally() {
        if (action) {
            action();
        }
    }
};

void demonstrateFinallyWithPropagation() {
    Finally guard([]() {
        cout << "Finally block executed." << endl;
    });
    Polynomial p("2*x^1+1*x^0");
    Polynomial res = p / Polynomial(0);
    cout << res.toString() << endl;
}

int main() {
    try {
        Polynomial invalid("3*x^-2+abc");
    } catch (const StringConversionException& e) {
        cout << e.getInfo() << endl;
    }

    try {
        Polynomial p("4*x^2+2*x^1+1*x^0");
        cout << "Coefficient at x^2: " << p[2] << endl;
        cout << p[5] << endl;
    } catch (const IndexOutOfRangeException& e) {
        cout << e.getInfo() << endl;
    }

    try {
        Polynomial p("3*x^1+1*x^0");
        Polynomial z(0);
        Polynomial r = p / z;
        cout << r.toString() << endl;
    } catch (const DivisionByZeroException& e) {
        cout << e.getInfo() << endl;
    }

    try {
        Polynomial big(DBL_MAX);
        Polynomial r = big + big;
        cout << r.toString() << endl;
    } catch (const OverflowException& e) {
        cout << e.getInfo() << endl;
    }

    try {
        throw 999;
    } catch (const Exception& e) {
        cout << e.getInfo() << endl;
    } catch (...) {
        cout << "Caught unexpected exception." << endl;
    }

    try {
        demonstrateFinallyWithPropagation();
    } catch (const Exception& e) {
        cout << "Outer catch received unhandled exception after finally: " << e.getInfo() << endl;
    }

    return 0;
}
