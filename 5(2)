#include <iostream>
#include <fstream>
#include <string>
#include <cstring>
#include <cmath>
#include <cfloat>
#include <cstdlib>
#include <sstream>
#include <vector>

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
        : Exception("Invalid polynomial string: " + input, 101) {}
};

class IndexOutOfRangeException : public Exception {
public:
    IndexOutOfRangeException(int index)
        : Exception("Index out of range: " + to_string(index), 102) {}
};

class DivisionByZeroException : public Exception {
public:
    DivisionByZeroException() : Exception("Division by zero polynomial", 103) {}
};

class OverflowException : public Exception {
public:
    OverflowException() : Exception("Arithmetic overflow", 104) {}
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

    double& operator[](int index) {
        if (index < 0 || index > degree) {
            throw IndexOutOfRangeException(index);
        }
        return coeffs[index];
    }

    const double& operator[](int index) const {
        if (index < 0 || index > degree) {
            throw IndexOutOfRangeException(index);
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
};

class Loader {
public:
    virtual ~Loader() = default;
    virtual string GetItem() = 0;
    virtual bool hasNext() const = 0;
};

class ConsoleLoader : public Loader {
private:
    istream& input;

public:
    ConsoleLoader(istream& in = cin) : input(in) {}

    string GetItem() override {
        string token;
        if (!(input >> token)) {
            throw Exception("Failed to read item from console", 201);
        }
        return token;
    }

    bool hasNext() const override {
        return input.good();
    }
};

class FileLoader : public Loader {
private:
    ifstream file;

public:
    FileLoader(const string& filename) : file(filename) {
        if (!file.is_open()) {
            throw Exception("Cannot open file: " + filename, 202);
        }
    }

    string GetItem() override {
        string token;
        if (!(file >> token)) {
            throw Exception("End of file reached", 203);
        }
        return token;
    }

    bool hasNext() const override {
        return file.peek() != EOF;
    }
};

template <typename T>
class IIterator {
public:
    virtual ~IIterator() = default;
    virtual const T& operator*() const = 0;
    virtual IIterator<T>& operator++() = 0;
    virtual bool hasNext() const = 0;
};

class ArithmeticExpression {
private:
    struct Node {
        bool isLeaf;
        char op;
        Polynomial value;
        Node* left;
        Node* right;

        Node(const Polynomial& val) : isLeaf(true), op('\0'), value(val), left(nullptr), right(nullptr) {}
        Node(char oper, Node* l, Node* r) : isLeaf(false), op(oper), value(0), left(l), right(r) {}
    };

    Node* root;
    Loader* loader;

    static Node* cloneTree(const Node* node) {
        if (node == nullptr) {
            return nullptr;
        }
        if (node->isLeaf) {
            return new Node(node->value);
        }
        return new Node(node->op, cloneTree(node->left), cloneTree(node->right));
    }

    static void destroyTree(Node* node) {
        if (node == nullptr) {
            return;
        }
        destroyTree(node->left);
        destroyTree(node->right);
        delete node;
    }

    static int precedence(char op) {
        if (op == '*' || op == '/') {
            return 2;
        }
        if (op == '+' || op == '-') {
            return 1;
        }
        throw Exception(string("Unsupported operator: ") + op, 204);
    }

    static Polynomial applyOp(char op, const Polynomial& a, const Polynomial& b) {
        if (op == '+') return a + b;
        if (op == '-') return a - b;
        if (op == '*') return a * b;
        if (op == '/') return a / b;
        throw Exception(string("Unsupported operator: ") + op, 204);
    }

    static Polynomial evaluateNode(const Node* node) {
        if (node == nullptr) {
            throw Exception("Empty expression", 205);
        }
        if (node->isLeaf) {
            return node->value;
        }
        return applyOp(node->op, evaluateNode(node->left), evaluateNode(node->right));
    }

    static bool stepNode(Node* node) {
        if (node == nullptr || node->isLeaf) {
            return false;
        }
        if (node->left->isLeaf && node->right->isLeaf) {
            Polynomial res = applyOp(node->op, node->left->value, node->right->value);
            delete node->left;
            delete node->right;
            node->left = nullptr;
            node->right = nullptr;
            node->isLeaf = true;
            node->op = '\0';
            node->value = res;
            return true;
        }
        if (stepNode(node->left)) {
            return true;
        }
        return stepNode(node->right);
    }

    static bool findNode(const Node* node, const Polynomial& target) {
        if (node == nullptr) {
            return false;
        }
        if (node->isLeaf) {
            return node->value == target;
        }
        return findNode(node->left, target) || findNode(node->right, target);
    }

    static void toStringDFS(const Node* node, ostringstream& oss) {
        if (node == nullptr) {
            return;
        }
        if (node->isLeaf) {
            oss << "(" << node->value.toString() << ")";
            return;
        }
        toStringDFS(node->left, oss);
        oss << " " << node->op << " ";
        toStringDFS(node->right, oss);
    }

    static void collectLeaves(const Node* node, vector<const Polynomial*>& out) {
        if (node == nullptr) {
            return;
        }
        if (node->isLeaf) {
            out.push_back(&node->value);
            return;
        }
        collectLeaves(node->left, out);
        collectLeaves(node->right, out);
    }

public:
    class Iterator : public IIterator<Polynomial> {
    private:
        vector<const Polynomial*> items;
        size_t index;

    public:
        Iterator(const Node* root) : index(0) {
            collectLeaves(root, items);
        }

        const Polynomial& operator*() const override {
            if (index >= items.size()) {
                throw IndexOutOfRangeException(static_cast<int>(index));
            }
            return *items[index];
        }

        Iterator& operator++() override {
            ++index;
            return *this;
        }

        bool hasNext() const override {
            return index < items.size();
        }
    };

    ArithmeticExpression(Loader* l = nullptr) : root(nullptr), loader(l) {}

    ArithmeticExpression(const ArithmeticExpression& other)
        : root(cloneTree(other.root)), loader(other.loader) {}

    ArithmeticExpression& operator=(const ArithmeticExpression& other) {
        if (this != &other) {
            destroyTree(root);
            root = cloneTree(other.root);
            loader = other.loader;
        }
        return *this;
    }

    ~ArithmeticExpression() {
        destroyTree(root);
    }

    void setLoader(Loader* l) {
        loader = l;
    }

    void addItemFromLoader() {
        if (loader == nullptr) {
            throw Exception("Loader is not set", 206);
        }
        if (root == nullptr) {
            string valStr = loader->GetItem();
            root = new Node(Polynomial(valStr.c_str()));
            return;
        }
        string opStr = loader->GetItem();
        if (opStr.size() != 1) {
            throw Exception("Invalid operator token: " + opStr, 204);
        }
        char op = opStr[0];
        int p = precedence(op);
        string valStr = loader->GetItem();
        Node* newLeaf = new Node(Polynomial(valStr.c_str()));
        if (p == 2 && !root->isLeaf && precedence(root->op) == 1) {
            root->right = new Node(op, root->right, newLeaf);
        } else {
            root = new Node(op, root, newLeaf);
        }
    }

    int Find(const char* str) const {
        Polynomial target(str);
        return findNode(root, target) ? 1 : 0;
    }

    void PrintExpression() const {
        if (root == nullptr) {
            cout << "(empty)" << endl;
            return;
        }
        ostringstream oss;
        toStringDFS(root, oss);
        cout << oss.str() << endl;
    }

    Polynomial Calculate() const {
        return evaluateNode(root);
    }

    bool CalculateStep() {
        return stepNode(root);
    }

    Iterator getIterator() const {
        return Iterator(root);
    }
};

class IComparer {
public:
    virtual ~IComparer() = default;
    virtual int Compare(const Polynomial& o1, const Polynomial& o2) const = 0;
};

class PolynomialDegreeSumComparer : public IComparer {
public:
    int Compare(const Polynomial& o1, const Polynomial& o2) const override {
        if (o1.getDegree() != o2.getDegree()) {
            return (o1.getDegree() > o2.getDegree()) ? 1 : -1;
        }
        double s1 = o1.coeffSum();
        double s2 = o2.coeffSum();
        if (fabs(s1 - s2) < 1e-9) {
            return 0;
        }
        return (s1 > s2) ? 1 : -1;
    }
};

class PolynomialCoeffSumComparer : public IComparer {
public:
    int Compare(const Polynomial& o1, const Polynomial& o2) const override {
        double s1 = o1.coeffSum();
        double s2 = o2.coeffSum();
        if (fabs(s1 - s2) < 1e-9) {
            return 0;
        }
        return (s1 > s2) ? 1 : -1;
    }
};

class VectorAnalog {
private:
    ArithmeticExpression** data;
    int size;
    int capacity;

    void resize(int newCap) {
        ArithmeticExpression** next = new ArithmeticExpression*[newCap];
        for (int i = 0; i < size; ++i) {
            next[i] = data[i];
        }
        delete[] data;
        data = next;
        capacity = newCap;
    }

public:
    class Iterator : public IIterator<ArithmeticExpression> {
    private:
        ArithmeticExpression** data;
        int size;
        int index;

    public:
        Iterator(ArithmeticExpression** data, int size) : data(data), size(size), index(0) {}

        const ArithmeticExpression& operator*() const override {
            if (index >= size) {
                throw IndexOutOfRangeException(index);
            }
            return *data[index];
        }

        Iterator& operator++() override {
            ++index;
            return *this;
        }

        bool hasNext() const override {
            return index < size;
        }
    };

    VectorAnalog(int initialCap = 4)
        : data(new ArithmeticExpression*[initialCap]), size(0), capacity(initialCap) {}

    ~VectorAnalog() {
        for (int i = 0; i < size; ++i) {
            delete data[i];
        }
        delete[] data;
    }

    void pushBack(const ArithmeticExpression& expr) {
        if (size == capacity) {
            resize(capacity * 2);
        }
        data[size++] = new ArithmeticExpression(expr);
    }

    void removeAt(int index) {
        if (index < 0 || index >= size) {
            throw IndexOutOfRangeException(index);
        }
        delete data[index];
        for (int i = index; i < size - 1; ++i) {
            data[i] = data[i + 1];
        }
        --size;
    }

    ArithmeticExpression& operator[](int index) {
        if (index < 0 || index >= size) {
            throw IndexOutOfRangeException(index);
        }
        return *data[index];
    }

    int getSize() const {
        return size;
    }

    Iterator getIterator() const {
        return Iterator(data, size);
    }

    void PrintAll() const {
        for (int i = 0; i < size; ++i) {
            cout << "[" << i << "] ";
            data[i]->PrintExpression();
            cout << "    Result: " << data[i]->Calculate().toString() << endl;
        }
    }

    void Sort(const IComparer& comparer) {
        for (int i = 0; i < size - 1; ++i) {
            for (int j = 0; j < size - i - 1; ++j) {
                if (comparer.Compare(data[j]->Calculate(), data[j + 1]->Calculate()) > 0) {
                    ArithmeticExpression* tmp = data[j];
                    data[j] = data[j + 1];
                    data[j + 1] = tmp;
                }
            }
        }
    }
};

int main() {
    try {
        ofstream outFile("expr_b.txt");
        outFile << "2*x^2+1*x^0 + 1*x^1 * 3*x^0" << endl;
        outFile.close();

        ConsoleLoader consoleLoader(cin);
        ArithmeticExpression A(&consoleLoader);
        cout << "Enter first polynomial for A, then 3 pairs (operator polynomial):" << endl;
        A.addItemFromLoader();
        A.addItemFromLoader();
        A.addItemFromLoader();
        A.addItemFromLoader();

        cout << "Expression A:" << endl;
        A.PrintExpression();
        cout << "Full calculation (tree unchanged): " << A.Calculate().toString() << endl;

        ArithmeticExpression A_copy = A;
        cout << "Step-by-step evaluation of A:" << endl;
        while (A_copy.CalculateStep()) {
            A_copy.PrintExpression();
        }

        FileLoader fileLoader("expr_b.txt");
        ArithmeticExpression B(&fileLoader);
        B.addItemFromLoader();
        B.addItemFromLoader();
        B.addItemFromLoader();

        cout << "Expression B loaded from file:" << endl;
        B.PrintExpression();

        B.setLoader(&consoleLoader);
        cout << "Enter one more action for B (operator polynomial):" << endl;
        B.addItemFromLoader();
        B.PrintExpression();

        cout << "Find \"1*x^1\" in B: " << B.Find("1*x^1") << endl;
        cout << "Elements of B via iterator:" << endl;
        for (auto it = B.getIterator(); it.hasNext(); ++it) {
            cout << (*it).toString() << endl;
        }

        istringstream s1("1*x^3+1*x^0 + 2*x^0");
        ConsoleLoader l1(s1);
        ArithmeticExpression E1(&l1);
        E1.addItemFromLoader();
        E1.addItemFromLoader();

        istringstream s2("5*x^1+10*x^0 * 2*x^0");
        ConsoleLoader l2(s2);
        ArithmeticExpression E2(&l2);
        E2.addItemFromLoader();
        E2.addItemFromLoader();

        istringstream s3("1*x^3+9*x^0 - 1*x^0");
        ConsoleLoader l3(s3);
        ArithmeticExpression E3(&l3);
        E3.addItemFromLoader();
        E3.addItemFromLoader();

        VectorAnalog vec;
        vec.pushBack(A);
        vec.pushBack(B);
        vec.pushBack(E1);
        vec.pushBack(E2);
        vec.pushBack(E3);

        PolynomialDegreeSumComparer cmp1;
        vec.Sort(cmp1);
        cout << endl << "Sorted by max degree, then coefficient sum:" << endl;
        vec.PrintAll();

        PolynomialCoeffSumComparer cmp2;
        vec.Sort(cmp2);
        cout << endl << "Sorted by coefficient sum:" << endl;
        vec.PrintAll();

        vec.removeAt(0);
        cout << endl << "After removing index 0 (size = " << vec.getSize() << "):" << endl;
        vec.PrintAll();
    } catch (const Exception& ex) {
        cout << ex.getInfo() << endl;
    } catch (const exception& ex) {
        cout << ex.what() << endl;
    }

    return 0;
}
