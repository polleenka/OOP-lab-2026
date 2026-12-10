#include <iostream>
#include <string>
#include <cstring>
#include <cmath>
#include <cfloat>
#include <cstdlib>
#include <sstream>

using namespace std;

class Polynomial {
private:
    double* coeffs;
    int degree;

    void setZero() {
        delete[] coeffs;
        degree = 0;
        coeffs = new double[1];
        coeffs[0] = 0.0;
    }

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

    bool parseFromString(const char* str) {
        if (str == nullptr) {
            return false;
        }
        string clean;
        for (size_t i = 0; str[i] != '\0'; ++i) {
            if (str[i] != ' ' && str[i] != '\t') {
                clean += str[i];
            }
        }
        if (clean.empty()) {
            return false;
        }

        int maxExp = 0;
        int termCount = 0;
        size_t pos = 0;
        while (pos < clean.size()) {
            size_t start = pos;
            if (clean[pos] == '+' || clean[pos] == '-') {
                ++pos;
            }
            if (pos >= clean.size() || clean[pos] == '+' || clean[pos] == '-') {
                return false;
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
                    return false;
                }
                exp = 0;
            } else {
                string cPart = term.substr(0, xPos);
                if (!cPart.empty() && cPart != "+" && cPart != "-") {
                    if (cPart.back() == '*') {
                        cPart.pop_back();
                    }
                    if (cPart.empty() || cPart == "+" || cPart == "-") {
                        return false;
                    }
                    char* endPtr = nullptr;
                    strtod(cPart.c_str(), &endPtr);
                    if (endPtr != cPart.c_str() + cPart.size()) {
                        return false;
                    }
                }
                string ePart = term.substr(xPos + 1);
                if (ePart.empty()) {
                    exp = 1;
                } else {
                    if (ePart[0] != '^' || ePart.size() == 1) {
                        return false;
                    }
                    char* endPtr = nullptr;
                    long parsedExp = strtol(ePart.c_str() + 1, &endPtr, 10);
                    if (endPtr != ePart.c_str() + ePart.size() || parsedExp < 0) {
                        return false;
                    }
                    exp = static_cast<int>(parsedExp);
                }
            }
            if (exp > maxExp) {
                maxExp = exp;
            }
            ++termCount;
        }

        if (termCount == 0) {
            return false;
        }

        double* parsed = new double[maxExp + 1];
        for (int i = 0; i <= maxExp; ++i) {
            parsed[i] = 0.0;
        }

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
                if (ePart.empty()) {
                    exp = 1;
                } else {
                    exp = static_cast<int>(strtol(ePart.c_str() + 1, nullptr, 10));
                }
            }
            if (overflowAdd(parsed[exp], coef)) {
                delete[] parsed;
                return false;
            }
            parsed[exp] += coef;
        }

        delete[] coeffs;
        coeffs = parsed;
        degree = maxExp;
        normalize();
        return true;
    }

public:
    Polynomial() : coeffs(new double[1]{0.0}), degree(0) {}

    Polynomial(double value) : coeffs(new double[1]{value}), degree(0) {
        normalize();
    }

    Polynomial(int value) : coeffs(new double[1]{static_cast<double>(value)}), degree(0) {
        normalize();
    }

    Polynomial(const double* coefficients, int deg) {
        if (coefficients == nullptr || deg < 0) {
            coeffs = new double[1]{0.0};
            degree = 0;
            return;
        }
        degree = deg;
        coeffs = new double[degree + 1];
        for (int i = 0; i <= degree; ++i) {
            coeffs[i] = coefficients[i];
        }
        normalize();
    }

    Polynomial(const char* str) : coeffs(new double[1]{0.0}), degree(0) {
        if (!parseFromString(str)) {
            setZero();
        }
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

    ~Polynomial() {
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
                setZero();
                return *this;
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
                setZero();
                return *this;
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
            setZero();
            return *this;
        }
        if (degree < rhs.degree) {
            setZero();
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

int main() {
    double c1[] = {-1.0, 0.0, 1.0};
    Polynomial a(c1, 2);
    Polynomial b("-1*x^0+1*x^1");
    Polynomial c(5.0);

    cout << "a = " << a.toString() << endl;
    cout << "b = " << b.toString() << endl;
    cout << "c = " << c.toString() << endl;

    cout << "Commutativity (a + b == b + a): " << ((a + b) == (b + a)) << endl;

    Polynomial d = a + b + c;
    cout << "d = a + b + c = " << d.toString() << endl;

    d = a + "222" + b + 111 + c;
    cout << "d = a + \"222\" + b + 111 + c = " << d.toString() << endl;

    d += 3;
    cout << "d += 3 -> " << d.toString() << endl;

    Polynomial q = a / b;
    cout << "a / b = " << q.toString() << endl;

    Polynomial zeroDiv = a / Polynomial(0);
    cout << "a / 0 = " << zeroDiv.toString() << endl;

    Polynomial big(DBL_MAX);
    Polynomial overflowRes = big + big;
    cout << "Overflow (DBL_MAX + DBL_MAX) = " << overflowRes.toString() << endl;

    Polynomial parsed(d.toString().c_str());
    cout << "Round-trip parse == d: " << (parsed == d) << endl;

    cout << "a > b: " << (a > b) << ", a < c: " << (a < c) << endl;

    Polynomial moved(move(c));
    cout << "Moved c: " << moved.toString() << endl;

    return 0;
}
