#include <iostream>
#include <fstream>
#include <string>
#include <cstring>
#include <cmath>
#include <cfloat>
#include <cstdlib>
#include <sstream>
#include <vector>
#include <map>
#include <memory>
#include <functional>
#include <algorithm>
#include <optional>
#include <iterator>
#include <type_traits>

using namespace std;

class Exception {
protected:
    string message;
    int errorCode;

public:
    Exception(const string& msg, int code) : message(msg), errorCode(code) {}
    virtual ~Exception() noexcept = default;
    virtual string getInfo() const {
        ostringstream oss;
        oss << "[Error " << errorCode << "] " << message;
        return oss.str();
    }
};

class StringConversionException : public Exception {
public:
    StringConversionException(const string& input)
        : Exception("Invalid conversion input: " + input, 101) {}
};

class DivisionByZeroException : public Exception {
public:
    DivisionByZeroException() : Exception("Division by zero", 103) {}
};

class OverflowException : public Exception {
public:
    OverflowException() : Exception("Arithmetic overflow", 104) {}
};

class UnregisteredOperationException : public Exception {
public:
    UnregisteredOperationException(const string& op)
        : Exception("Unregistered operation: " + op, 301) {}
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
    Polynomial(double value) : coeffs(new double[1]{value}), degree(0) { normalize(); }
    Polynomial(int value) : coeffs(new double[1]{static_cast<double>(value)}), degree(0) { normalize(); }

    Polynomial(const char* str) : coeffs(nullptr), degree(0) {
        if (str == nullptr) {
            throw StringConversionException("nullptr");
        }
        string raw(str);
        string clean;
        for (char ch : raw) {
            if (ch != ' ' && ch != '\t') {
                clean += ch;
            }
        }
        if (clean.empty()) {
            throw StringConversionException(raw);
        }

        int maxExp = 0;
        size_t pos = 0;
        while (pos < clean.size()) {
            size_t start = pos;
            if (clean[pos] == '+' || clean[pos] == '-') {
                ++pos;
            }
            if (pos >= clean.size() || clean[pos] == '+' || clean[pos] == '-') {
                throw StringConversionException(raw);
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
                    throw StringConversionException(raw);
                }
            } else {
                string cPart = term.substr(0, xPos);
                if (!cPart.empty() && cPart != "+" && cPart != "-") {
                    if (cPart.back() == '*') {
                        cPart.pop_back();
                    }
                    if (cPart.empty() || cPart == "+" || cPart == "-") {
                        throw StringConversionException(raw);
                    }
                    char* endPtr = nullptr;
                    strtod(cPart.c_str(), &endPtr);
                    if (endPtr != cPart.c_str() + cPart.size()) {
                        throw StringConversionException(raw);
                    }
                }
                string ePart = term.substr(xPos + 1);
                if (ePart.empty()) {
                    exp = 1;
                } else {
                    if (ePart[0] != '^' || ePart.size() == 1) {
                        throw StringConversionException(raw);
                    }
                    char* endPtr = nullptr;
                    long parsedExp = strtol(ePart.c_str() + 1, &endPtr, 10);
                    if (endPtr != ePart.c_str() + ePart.size() || parsedExp < 0) {
                        throw StringConversionException(raw);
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
                    throw OverflowException();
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
            double* next = new double[other.degree + 1];
            for (int i = 0; i <= other.degree; ++i) {
                next[i] = other.coeffs[i];
            }
            delete[] coeffs;
            coeffs = next;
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
                throw OverflowException();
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
                throw OverflowException();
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
            throw DivisionByZeroException();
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

    bool operator<(const Polynomial& rhs) const {
        return coeffSum() < rhs.coeffSum();
    }

    bool operator>(const Polynomial& rhs) const {
        return coeffSum() > rhs.coeffSum();
    }

    friend ostream& operator<<(ostream& os, const Polynomial& p) {
        os << p.toString();
        return os;
    }
};

template <typename T>
T parseToken(const string& token) {
    if constexpr (is_same_v<T, Polynomial>) {
        return Polynomial(token.c_str());
    } else {
        istringstream iss(token);
        T val;
        if (!(iss >> val) || !iss.eof()) {
            throw StringConversionException(token);
        }
        return val;
    }
}

template <typename T>
class Loader {
public:
    virtual ~Loader() = default;
    virtual string GetRawToken() = 0;
    virtual T GetItem() {
        return parseToken<T>(GetRawToken());
    }
};

template <typename T>
class ConsoleLoader : public Loader<T> {
private:
    istream& input;

public:
    ConsoleLoader(istream& in = cin) : input(in) {}

    string GetRawToken() override {
        string token;
        if (!(input >> token)) {
            throw Exception("Failed to read token from console", 201);
        }
        return token;
    }
};

template <typename T>
class FileLoader : public Loader<T> {
private:
    ifstream file;

public:
    FileLoader(const string& filename) : file(filename) {
        if (!file.is_open()) {
            throw Exception("Cannot open file: " + filename, 202);
        }
    }

    string GetRawToken() override {
        string token;
        if (!(file >> token)) {
            throw Exception("Failed to read token from file", 203);
        }
        return token;
    }
};

template <typename T>
class OperationRegistry {
private:
    map<string, function<T(const T&, const T&)>> operations;

    OperationRegistry() {
        operations["+"] = [](const T& a, const T& b) { return a + b; };
        operations["-"] = [](const T& a, const T& b) { return a - b; };
        operations["*"] = [](const T& a, const T& b) { return a * b; };
        operations["/"] = [](const T& a, const T& b) {
            if constexpr (is_arithmetic_v<T>) {
                if (fabs(static_cast<double>(b)) < 1e-12) {
                    throw DivisionByZeroException();
                }
            }
            return a / b;
        };
    }

public:
    OperationRegistry(const OperationRegistry&) = delete;
    OperationRegistry& operator=(const OperationRegistry&) = delete;

    static OperationRegistry<T>& GetInstance() {
        static OperationRegistry<T> instance;
        return instance;
    }

    void Register(const string& opName, function<T(const T&, const T&)> functor) {
        operations[opName] = move(functor);
    }

    function<T(const T&, const T&)> Get(const string& opName) const {
        auto it = operations.find(opName);
        if (it == operations.end()) {
            throw UnregisteredOperationException(opName);
        }
        return it->second;
    }
};

template <typename T>
class WeightedAddFunctor {
private:
    double alpha;
    double beta;

public:
    WeightedAddFunctor(double alpha, double beta) : alpha(alpha), beta(beta) {}

    T operator()(const T& a, const T& b) const {
        return T(alpha) * a + T(beta) * b;
    }
};

template <typename T>
class ArithmeticExpression {
private:
    struct Node {
        bool isLeaf;
        string action;
        T value;
        unique_ptr<Node> left;
        unique_ptr<Node> right;

        Node(const T& val) : isLeaf(true), action(""), value(val), left(nullptr), right(nullptr) {}

        Node(const string& act, unique_ptr<Node> l, unique_ptr<Node> r)
            : isLeaf(false), action(act), value(T()), left(move(l)), right(move(r)) {}

        T getLeftResult() const {
            return left->Calculate();
        }

        T getRightResult() const {
            return right->Calculate();
        }

        T Calculate() const {
            if (isLeaf) {
                return value;
            }
            auto operation = OperationRegistry<T>::GetInstance().Get(this->action);
            return operation(getLeftResult(), getRightResult());
        }
    };

    unique_ptr<Node> root;
    Loader<T>* loader;

    static unique_ptr<Node> cloneTree(const Node* node) {
        if (node == nullptr) {
            return nullptr;
        }
        if (node->isLeaf) {
            return make_unique<Node>(node->value);
        }
        return make_unique<Node>(node->action, cloneTree(node->left.get()), cloneTree(node->right.get()));
    }

    static int precedence(const string& op) {
        if (op == "*" || op == "/") {
            return 2;
        }
        return 1;
    }

    static void toStringDFS(const Node* node, ostringstream& oss) {
        if (node == nullptr) {
            return;
        }
        if (node->isLeaf) {
            oss << "(" << node->value << ")";
            return;
        }
        toStringDFS(node->left.get(), oss);
        oss << " " << node->action << " ";
        toStringDFS(node->right.get(), oss);
    }

    static void collectLeaves(const Node* node, vector<const T*>& out) {
        if (node == nullptr) {
            return;
        }
        if (node->isLeaf) {
            out.push_back(&node->value);
            return;
        }
        collectLeaves(node->left.get(), out);
        collectLeaves(node->right.get(), out);
    }

public:
    class Iterator {
    private:
        vector<const T*> leaves;
        size_t index;

    public:
        using iterator_category = forward_iterator_tag;
        using value_type = T;
        using difference_type = ptrdiff_t;
        using pointer = const T*;
        using reference = const T&;

        Iterator() : index(0) {}

        Iterator(const Node* rootNode, bool isEnd) : index(0) {
            collectLeaves(rootNode, leaves);
            if (isEnd) {
                index = leaves.size();
            }
        }

        const T& operator*() const {
            return *leaves[index];
        }

        const T* operator->() const {
            return leaves[index];
        }

        Iterator& operator++() {
            ++index;
            return *this;
        }

        Iterator operator++(int) {
            Iterator tmp = *this;
            ++index;
            return tmp;
        }

        bool operator==(const Iterator& other) const {
            return index == other.index;
        }

        bool operator!=(const Iterator& other) const {
            return index != other.index;
        }
    };

    ArithmeticExpression(Loader<T>* l = nullptr) : root(nullptr), loader(l) {}

    ArithmeticExpression(const ArithmeticExpression& other)
        : root(cloneTree(other.root.get())), loader(other.loader) {}

    ArithmeticExpression(ArithmeticExpression&& other) noexcept = default;

    ArithmeticExpression& operator=(const ArithmeticExpression& other) {
        if (this != &other) {
            root = cloneTree(other.root.get());
            loader = other.loader;
        }
        return *this;
    }

    ArithmeticExpression& operator=(ArithmeticExpression&& other) noexcept = default;

    ~ArithmeticExpression() = default;

    void setLoader(Loader<T>* l) {
        loader = l;
    }

    void addItemFromLoader() {
        if (loader == nullptr) {
            throw Exception("Loader is not set", 206);
        }
        if (!root) {
            T val = loader->GetItem();
            root = make_unique<Node>(val);
            return;
        }
        string op = loader->GetRawToken();
        T val = loader->GetItem();
        unique_ptr<Node> newLeaf = make_unique<Node>(val);
        if (precedence(op) == 2 && !root->isLeaf && precedence(root->action) == 1) {
            root->right = make_unique<Node>(op, move(root->right), move(newLeaf));
        } else {
            root = make_unique<Node>(op, move(root), move(newLeaf));
        }
    }

    T Calculate() const {
        if (!root) {
            throw Exception("Empty expression", 205);
        }
        return root->Calculate();
    }

    string ToString() const {
        if (!root) {
            return "(empty)";
        }
        ostringstream oss;
        toStringDFS(root.get(), oss);
        return oss.str();
    }

    void PrintExpression() const {
        cout << ToString() << endl;
    }

    Iterator begin() const {
        return Iterator(root.get(), false);
    }

    Iterator end() const {
        return Iterator(root.get(), true);
    }
};

template <typename T>
class OperandAccumulator {
private:
    optional<T> totalSum;
    optional<T> minItem;
    optional<T> maxItem;
    size_t count;

public:
    OperandAccumulator() : count(0) {}

    void operator()(const T& item) {
        if (!totalSum.has_value()) {
            totalSum = item;
            minItem = item;
            maxItem = item;
        } else {
            totalSum = *totalSum + item;
            if (item < *minItem) {
                minItem = item;
            }
            if (item > *maxItem) {
                maxItem = item;
            }
        }
        ++count;
    }

    friend ostream& operator<<(ostream& os, const OperandAccumulator<T>& acc) {
        os << "Operands count: " << acc.count;
        if (acc.totalSum.has_value()) {
            os << " | Sum: " << *acc.totalSum
               << " | Min: " << *acc.minItem
               << " | Max: " << *acc.maxItem;
        }
        return os;
    }
};

template <typename T>
class ExpressionAggregator {
private:
    optional<T> totalSum;
    optional<T> maxResult;
    string maxExpr;
    size_t count;

public:
    ExpressionAggregator() : count(0) {}

    void operator()(const ArithmeticExpression<T>& expr) {
        T result = expr.Calculate();
        if (!totalSum.has_value()) {
            totalSum = result;
            maxResult = result;
            maxExpr = expr.ToString();
        } else {
            totalSum = *totalSum + result;
            if (result > *maxResult) {
                maxResult = result;
                maxExpr = expr.ToString();
            }
        }
        ++count;
    }

    friend ostream& operator<<(ostream& os, const ExpressionAggregator<T>& agg) {
        os << "Expressions count: " << agg.count;
        if (agg.totalSum.has_value()) {
            os << " | Total sum: " << *agg.totalSum
               << " | Max result: " << *agg.maxResult
               << " (Expr: " << agg.maxExpr << ")";
        }
        return os;
    }
};

int main() {
    try {
        OperationRegistry<double>::GetInstance().Register("wadd", WeightedAddFunctor<double>(2.0, 3.0));
        OperationRegistry<Polynomial>::GetInstance().Register("wadd", WeightedAddFunctor<Polynomial>(2.0, 3.0));

        ofstream dFile("double_expr.txt");
        dFile << "10 + 4 * 2" << endl;
        dFile.close();

        FileLoader<double> dFileLoader("double_expr.txt");
        ArithmeticExpression<double> dExpr1(&dFileLoader);
        dExpr1.addItemFromLoader();
        dExpr1.addItemFromLoader();
        dExpr1.addItemFromLoader();

        istringstream dStream("5 wadd 3");
        ConsoleLoader<double> dConsoleLoader(dStream);
        ArithmeticExpression<double> dExpr2(&dConsoleLoader);
        dExpr2.addItemFromLoader();
        dExpr2.addItemFromLoader();

        vector<ArithmeticExpression<double>> doubleExpressions;
        doubleExpressions.push_back(dExpr1);
        doubleExpressions.push_back(dExpr2);

        cout << "=== Double Expressions ===" << endl;
        for (const auto& expr : doubleExpressions) {
            expr.PrintExpression();
            cout << "Result: " << expr.Calculate() << endl;
            OperandAccumulator<double> acc = for_each(expr.begin(), expr.end(), OperandAccumulator<double>());
            cout << acc << endl;
        }

        ExpressionAggregator<double> dStats = for_each(doubleExpressions.begin(), doubleExpressions.end(), ExpressionAggregator<double>());
        cout << dStats << endl;

        ofstream pFile("poly_expr.txt");
        pFile << "2*x^2+1*x^0 + 1*x^1 * 3*x^0" << endl;
        pFile.close();

        FileLoader<Polynomial> pFileLoader("poly_expr.txt");
        ArithmeticExpression<Polynomial> pExpr1(&pFileLoader);
        pExpr1.addItemFromLoader();
        pExpr1.addItemFromLoader();
        pExpr1.addItemFromLoader();

        istringstream pStream("1*x^1+2*x^0 wadd 3*x^2+1*x^0");
        ConsoleLoader<Polynomial> pConsoleLoader(pStream);
        ArithmeticExpression<Polynomial> pExpr2(&pConsoleLoader);
        pExpr2.addItemFromLoader();
        pExpr2.addItemFromLoader();

        vector<ArithmeticExpression<Polynomial>> polyExpressions;
        polyExpressions.push_back(pExpr1);
        polyExpressions.push_back(pExpr2);

        cout << endl << "=== Polynomial Expressions ===" << endl;
        for (const auto& expr : polyExpressions) {
            expr.PrintExpression();
            cout << "Result: " << expr.Calculate() << endl;
            OperandAccumulator<Polynomial> acc = for_each(expr.begin(), expr.end(), OperandAccumulator<Polynomial>());
            cout << acc << endl;
        }

        ExpressionAggregator<Polynomial> pStats = for_each(polyExpressions.begin(), polyExpressions.end(), ExpressionAggregator<Polynomial>());
        cout << pStats << endl;

        cout << endl << "=== Error Handling ===" << endl;
        try {
            istringstream badStream("2 unknown 3");
            ConsoleLoader<double> badLoader(badStream);
            ArithmeticExpression<double> badExpr(&badLoader);
            badExpr.addItemFromLoader();
            badExpr.addItemFromLoader();
            cout << badExpr.Calculate() << endl;
        } catch (const UnregisteredOperationException& ex) {
            cout << ex.getInfo() << endl;
        }

        try {
            istringstream divStream("1*x^1 / 0*x^0");
            ConsoleLoader<Polynomial> divLoader(divStream);
            ArithmeticExpression<Polynomial> divExpr(&divLoader);
            divExpr.addItemFromLoader();
            divExpr.addItemFromLoader();
            cout << divExpr.Calculate() << endl;
        } catch (const DivisionByZeroException& ex) {
            cout << ex.getInfo() << endl;
        }
    } catch (const Exception& ex) {
        cout << ex.getInfo() << endl;
    } catch (const exception& ex) {
        cout << ex.what() << endl;
    }

    return 0;
}
