#include <iostream>
#include <cmath>
#include <stdexcept>

using namespace std;

const double PI = 3.14159265358979323846;

struct Point {
    double x;
    double y;
    double z;

    Point(double x = 0.0, double y = 0.0, double z = 0.0) : x(x), y(y), z(z) {}
};

class VertexIterator {
private:
    const Point* data;
    int size;
    int index;

public:
    VertexIterator(const Point* data, int size, int index = 0)
        : data(data), size(size), index(index) {}

    bool hasNext() const {
        return index < size;
    }

    const Point& operator*() const {
        return data[index];
    }

    VertexIterator& operator++() {
        ++index;
        return *this;
    }

    bool operator!=(const VertexIterator& other) const {
        return index != other.index;
    }
};

class Body {
protected:
    Point center;

public:
    Body(const Point& center) : center(center) {}

    virtual ~Body() = default;

    Point getCenter() const {
        return center;
    }

    virtual VertexIterator getVerteces() const = 0;
};

class Body2D : public Body {
public:
    Body2D(const Point& center) : Body(center) {}

    virtual double getPerimeter() const = 0;
    virtual double getArea() const = 0;
};

class Body3D : public Body {
public:
    Body3D(const Point& center) : Body(center) {}

    virtual double getVolume() const = 0;
    virtual double getSurfaceArea() const = 0;
};

class Parallelogram : public Body2D {
private:
    double sideA;
    double sideB;
    double angleRad;
    Point vertices[4];

    void computeVertices() {
        double dxA = sideA / 2.0;
        double dxB = (sideB * cos(angleRad)) / 2.0;
        double dyB = (sideB * sin(angleRad)) / 2.0;
        vertices[0] = Point(center.x - dxA - dxB, center.y - dyB, 0.0);
        vertices[1] = Point(center.x + dxA - dxB, center.y - dyB, 0.0);
        vertices[2] = Point(center.x + dxA + dxB, center.y + dyB, 0.0);
        vertices[3] = Point(center.x - dxA + dxB, center.y + dyB, 0.0);
    }

public:
    Parallelogram(const Point& center, double a, double b, double angleDegrees)
        : Body2D(center), sideA(a), sideB(b), angleRad(angleDegrees * PI / 180.0) {
        computeVertices();
    }

    double getPerimeter() const override {
        return 2.0 * (sideA + sideB);
    }

    double getArea() const override {
        return sideA * sideB * sin(angleRad);
    }

    VertexIterator getVerteces() const override {
        return VertexIterator(vertices, 4, 0);
    }
};

class Ellipse : public Body2D {
private:
    double semiMajor;
    double semiMinor;

public:
    Ellipse(const Point& center, double a, double b)
        : Body2D(center), semiMajor(a), semiMinor(b) {}

    double getPerimeter() const override {
        return PI * (3.0 * (semiMajor + semiMinor) - sqrt((3.0 * semiMajor + semiMinor) * (semiMajor + 3.0 * semiMinor)));
    }

    double getArea() const override {
        return PI * semiMajor * semiMinor;
    }

    VertexIterator getVerteces() const override {
        throw logic_error("Ellipse does not have vertices");
    }
};

class Parallelepiped : public Body3D {
private:
    double length;
    double width;
    double height;
    Point vertices[8];

    void computeVertices() {
        double hx = length / 2.0;
        double hy = width / 2.0;
        double hz = height / 2.0;
        int idx = 0;
        for (int sx : {-1, 1}) {
            for (int sy : {-1, 1}) {
                for (int sz : {-1, 1}) {
                    vertices[idx++] = Point(center.x + sx * hx, center.y + sy * hy, center.z + sz * hz);
                }
            }
        }
    }

public:
    Parallelepiped(const Point& center, double l, double w, double h)
        : Body3D(center), length(l), width(w), height(h) {
        computeVertices();
    }

    double getVolume() const override {
        return length * width * height;
    }

    double getSurfaceArea() const override {
        return 2.0 * (length * width + width * height + height * length);
    }

    VertexIterator getVerteces() const override {
        return VertexIterator(vertices, 8, 0);
    }
};

class Sphere : public Body3D {
private:
    double radius;

public:
    Sphere(const Point& center, double r) : Body3D(center), radius(r) {}

    double getVolume() const override {
        return (4.0 / 3.0) * PI * radius * radius * radius;
    }

    double getSurfaceArea() const override {
        return 4.0 * PI * radius * radius;
    }

    VertexIterator getVerteces() const override {
        throw logic_error("Sphere does not have vertices");
    }
};

int main() {
    Parallelogram p(Point(1.0, 2.0), 6.0, 4.0, 60.0);
    Ellipse e(Point(0.0, 0.0), 5.0, 3.0);
    Parallelepiped box(Point(0.0, 0.0, 0.0), 2.0, 3.0, 4.0);
    Sphere s(Point(1.0, 1.0, 1.0), 3.0);

    cout << "Parallelogram -> Perimeter: " << p.getPerimeter() << ", Area: " << p.getArea() << endl;
    cout << "Parallelogram vertices:" << endl;
    for (VertexIterator it = p.getVerteces(); it.hasNext(); ++it) {
        Point v = *it;
        cout << "  (" << v.x << ", " << v.y << ")" << endl;
    }

    cout << "Ellipse -> Perimeter: " << e.getPerimeter() << ", Area: " << e.getArea() << endl;
    try {
        e.getVerteces();
    } catch (const logic_error& ex) {
        cout << "Ellipse vertices: " << ex.what() << endl;
    }

    cout << "Parallelepiped -> Volume: " << box.getVolume() << ", Surface Area: " << box.getSurfaceArea() << endl;
    cout << "Parallelepiped vertices:" << endl;
    for (VertexIterator it = box.getVerteces(); it.hasNext(); ++it) {
        Point v = *it;
        cout << "  (" << v.x << ", " << v.y << ", " << v.z << ")" << endl;
    }

    cout << "Sphere -> Volume: " << s.getVolume() << ", Surface Area: " << s.getSurfaceArea() << endl;
    try {
        s.getVerteces();
    } catch (const logic_error& ex) {
        cout << "Sphere vertices: " << ex.what() << endl;
    }

    return 0;
}
