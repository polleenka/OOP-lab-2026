#include <iostream>
#include <string>

using namespace std;

class DevelopmentTask {
private:
    string name;
    string description;
    const string type;
    double timeEstimate;
    static int count;

public:
    DevelopmentTask() : name("Untitled"), description("None"), type("Feature"), timeEstimate(0.0) {
        ++count;
    }

    DevelopmentTask(const string& name, const string& description, const string& type, double timeEstimate)
        : name(name), description(description), type(type), timeEstimate(timeEstimate) {
        ++count;
    }

    DevelopmentTask(const string& name, const string& type)
        : name(name), description("No description"), type(type), timeEstimate(1.0) {
        ++count;
    }

    ~DevelopmentTask() {
        --count;
    }

    string getName() const {
        return name;
    }

    void setName(const string& value) {
        name = value;
    }

    string getDescription() const {
        return description;
    }

    void setDescription(const string& value) {
        description = value;
    }

    string getType() const {
        return type;
    }

    double getTimeEstimate() const {
        return timeEstimate;
    }

    void setTimeEstimate(double value) {
        timeEstimate = value;
    }

    static int getCount() {
        return count;
    }

    void print() const {
        cout << "Task: " << name
             << " | Description: " << description
             << " | Type: " << type
             << " | Estimate: " << timeEstimate << "h" << endl;
    }
};

int DevelopmentTask::count = 0;

class Developer {
private:
    string fullName;
    string position;
    string specialization;
    DevelopmentTask** tasks;
    int taskCount;
    int capacity;
    static int count;

    void resize(int newCapacity) {
        DevelopmentTask** newTasks = new DevelopmentTask*[newCapacity];
        for (int i = 0; i < taskCount; ++i) {
            newTasks[i] = tasks[i];
        }
        delete[] tasks;
        tasks = newTasks;
        capacity = newCapacity;
    }

public:
    Developer()
        : fullName("Unknown"), position("Intern"), specialization("General"),
          tasks(nullptr), taskCount(0), capacity(0) {
        ++count;
    }

    Developer(const string& fullName, const string& position, const string& specialization, int initialCapacity)
        : fullName(fullName), position(position), specialization(specialization),
          taskCount(0), capacity(initialCapacity > 0 ? initialCapacity : 2) {
        tasks = new DevelopmentTask*[capacity];
        ++count;
    }

    Developer(const string& fullName, const string& position)
        : fullName(fullName), position(position), specialization("Backend"),
          tasks(nullptr), taskCount(0), capacity(0) {
        ++count;
    }

    ~Developer() {
        delete[] tasks;
        --count;
    }

    string getFullName() const {
        return fullName;
    }

    void setFullName(const string& value) {
        fullName = value;
    }

    string getPosition() const {
        return position;
    }

    void setPosition(const string& value) {
        position = value;
    }

    string getSpecialization() const {
        return specialization;
    }

    void setSpecialization(const string& value) {
        specialization = value;
    }

    int getTaskCount() const {
        return taskCount;
    }

    DevelopmentTask* getTask(int index) const {
        if (index >= 0 && index < taskCount) {
            return tasks[index];
        }
        return nullptr;
    }

    void addTask(DevelopmentTask* task) {
        if (task == nullptr) {
            return;
        }
        if (taskCount == capacity) {
            int newCap = (capacity == 0) ? 2 : capacity * 2;
            resize(newCap);
        }
        tasks[taskCount++] = task;
    }

    static int getCount() {
        return count;
    }

    void print() const {
        cout << "Developer: " << fullName
             << " | Position: " << position
             << " | Specialization: " << specialization
             << " | Tasks (" << taskCount << "):" << endl;
        for (int i = 0; i < taskCount; ++i) {
            cout << "  ";
            tasks[i]->print();
        }
    }
};

int Developer::count = 0;

int main() {
    cout << "Initial counts -> Tasks: " << DevelopmentTask::getCount()
         << ", Developers: " << Developer::getCount() << endl;

    DevelopmentTask* t1 = new DevelopmentTask();
    DevelopmentTask* t2 = new DevelopmentTask("Auth Module", "Implement JWT authentication", "Backend", 8.5);
    DevelopmentTask* t3 = new DevelopmentTask("Fix Crash", "Bugfix");

    t1->setName("Database Migration");
    t1->setDescription("Add user table");
    t1->setTimeEstimate(4.0);

    cout << "Updated t1 name: " << t1->getName() << ", type: " << t1->getType() << endl;

    Developer* d1 = new Developer();
    Developer* d2 = new Developer("Ella Andersen", "Middle Developer", "C++", 2);
    Developer* d3 = new Developer("Alex Smith", "Junior Developer");

    d1->setFullName("Ivan Petrenko");
    d1->setPosition("Senior Developer");
    d1->setSpecialization("Architecture");

    d2->addTask(t1);
    d2->addTask(t2);
    d2->addTask(t3);
    d3->addTask(t3);

    cout << endl << "Counts before deletion -> Tasks: " << DevelopmentTask::getCount()
         << ", Developers: " << Developer::getCount() << endl;

    d1->print();
    d2->print();
    d3->print();

    delete d1;
    delete d2;
    delete d3;
    delete t1;
    delete t2;
    delete t3;

    cout << endl << "Counts after deletion -> Tasks: " << DevelopmentTask::getCount()
         << ", Developers: " << Developer::getCount() << endl;

    return 0;
}
