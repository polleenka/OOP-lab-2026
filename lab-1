#include <iostream>
#include <cstdlib>
#include <ctime>

using namespace std;

int getRowSum(int* row, int size) {
    int sum = 0;
    for (int i = 0; i < size; i++) {
        sum += row[i];
    }
    return sum;
}

void printMatrix(int** matrix, int size) {
    for (int i = 0; i < size; i++) {
        for (int j = 0; j < size; j++) {
            cout << matrix[i][j] << "\t";
        }
        cout << "| Sum: " << getRowSum(matrix[i], size) << endl;
    }
}

int main() {
    srand(time(0));
    const int SIZE = 10;

    int** matrix = new int*[SIZE];
    for (int i = 0; i < SIZE; i++) {
        matrix[i] = new int[SIZE];
        for (int j = 0; j < SIZE; j++) {
            matrix[i][j] = rand() % 11;
        }
    }

    cout << "Initial matrix:" << endl;
    printMatrix(matrix, SIZE);

    for (int i = 0; i < SIZE - 1; i++) {
        for (int j = 0; j < SIZE - i - 1; j++) {
            if (getRowSum(matrix[j], SIZE) < getRowSum(matrix[j + 1], SIZE)) {
                int* temp = matrix[j];
                matrix[j] = matrix[j + 1];
                matrix[j + 1] = temp;
            }
        }
    }

    cout << "\nSorted matrix:" << endl;
    printMatrix(matrix, SIZE);

    for (int i = 0; i < SIZE; i++) {
        delete[] matrix[i];
    }
    delete[] matrix;

    return 0;
}
