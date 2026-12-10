#include <iostream>
#include <string>
#include <vector>
#include <algorithm>
#include <utility>

using namespace std;

class Node {
public:
    string name;
    vector<Node*> neighbors;

    Node(const string& name) : name(name) {}
};

class Graph {
private:
    Node* start;
    vector<Node*> nodes;

    void clear() {
        for (Node* n : nodes) {
            delete n;
        }
        nodes.clear();
        start = nullptr;
    }

    void copyFrom(const Graph& other) {
        if (other.nodes.empty()) {
            start = nullptr;
            return;
        }
        nodes.reserve(other.nodes.size());
        for (Node* n : other.nodes) {
            nodes.push_back(new Node(n->name));
        }
        for (size_t i = 0; i < other.nodes.size(); ++i) {
            if (other.nodes[i] == other.start) {
                start = nodes[i];
            }
            for (Node* nb : other.nodes[i]->neighbors) {
                auto it = find(other.nodes.begin(), other.nodes.end(), nb);
                if (it != other.nodes.end()) {
                    size_t idx = static_cast<size_t>(distance(other.nodes.begin(), it));
                    nodes[i]->neighbors.push_back(nodes[idx]);
                }
            }
        }
    }

    Node* findNode(const string& name) const {
        for (Node* n : nodes) {
            if (n->name == name) {
                return n;
            }
        }
        return nullptr;
    }

public:
    Graph() : start(nullptr) {}

    Graph(const Graph& other) : start(nullptr) {
        copyFrom(other);
    }

    Graph(Graph&& other) noexcept : start(other.start), nodes(move(other.nodes)) {
        other.start = nullptr;
    }

    ~Graph() {
        clear();
    }

    Graph& operator=(const Graph& other) {
        if (this != &other) {
            clear();
            copyFrom(other);
        }
        return *this;
    }

    Graph& operator=(Graph&& other) noexcept {
        if (this != &other) {
            clear();
            start = other.start;
            nodes = move(other.nodes);
            other.start = nullptr;
        }
        return *this;
    }

    void addNode(const string& name) {
        if (findNode(name) != nullptr) {
            return;
        }
        Node* node = new Node(name);
        nodes.push_back(node);
        if (start == nullptr) {
            start = node;
        }
    }

    void addEdge(const string& name1, const string& name2) {
        Node* n1 = findNode(name1);
        Node* n2 = findNode(name2);
        if (n1 == nullptr || n2 == nullptr || n1 == n2) {
            return;
        }
        if (find(n1->neighbors.begin(), n1->neighbors.end(), n2) == n1->neighbors.end()) {
            n1->neighbors.push_back(n2);
        }
        if (find(n2->neighbors.begin(), n2->neighbors.end(), n1) == n2->neighbors.end()) {
            n2->neighbors.push_back(n1);
        }
    }

    Graph& operator-=(const string& name) {
        Node* target = findNode(name);
        if (target == nullptr) {
            return *this;
        }
        for (Node* n : nodes) {
            auto it = find(n->neighbors.begin(), n->neighbors.end(), target);
            if (it != n->neighbors.end()) {
                n->neighbors.erase(it);
            }
        }
        auto it = find(nodes.begin(), nodes.end(), target);
        if (it != nodes.end()) {
            nodes.erase(it);
        }
        if (start == target) {
            start = nodes.empty() ? nullptr : nodes[0];
        }
        delete target;
        return *this;
    }

    void print(const string& label) const {
        cout << label << " (start: " << (start ? start->name : "none") << "):" << endl;
        for (Node* n : nodes) {
            cout << "  " << n->name << " -> ";
            for (Node* nb : n->neighbors) {
                cout << nb->name << " ";
            }
            cout << endl;
        }
    }
};

int main() {
    Graph* A = new Graph();
    A->addNode("V1");
    A->addNode("V2");
    A->addNode("V3");
    A->addNode("V4");
    A->addEdge("V1", "V2");
    A->addEdge("V1", "V3");
    A->addEdge("V2", "V4");
    A->addEdge("V3", "V4");
    A->print("A");

    Graph* B = new Graph(*A);
    *B -= "V2";
    B->print("B after removing V2");

    delete A;
    A = nullptr;

    Graph* C = new Graph();
    *C = *B;
    C->print("C = B");

    A = new Graph();
    *A = move(*C);
    A->print("A after move from C");
    C->print("C after move");

    delete A;
    delete B;
    delete C;

    return 0;
}
