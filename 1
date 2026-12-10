#include <iostream>
#include <cstdlib>
#include <ctime>

using namespace std;

int rowSum(const int* row, int cols) {
    int sum = 0;
    for (int j = 0; j < cols; ++j) {
        sum += row[j];
    }
    return sum;
}

void printMatrix(int** matrix, int rows, int cols) {
    for (int i = 0; i < rows; ++i) {
        for (int j = 0; j < cols; ++j) {
            cout << matrix[i][j] << "\t";
        }
        cout << "| Sum: " << rowSum(matrix[i], cols) << endl;
    }
}

void sortRowsDescending(int** matrix, int rows, int cols) {
    for (int i = 0; i < rows - 1; ++i) {
        for (int j = 0; j < rows - i - 1; ++j) {
            if (rowSum(matrix[j], cols) < rowSum(matrix[j + 1], cols)) {
                int* temp = matrix[j];
                matrix[j] = matrix[j + 1];
                matrix[j + 1] = temp;
            }
        }
    }
}

int main() {
    srand(static_cast<unsigned int>(time(nullptr)));
    const int SIZE = 10;

    int** matrix = new int*[SIZE];
    for (int i = 0; i < SIZE; ++i) {
        matrix[i] = new int[SIZE];
        for (int j = 0; j < SIZE; ++j) {
            matrix[i][j] = rand() % 11;
        }
    }

    cout << "Initial array:" << endl;
    printMatrix(matrix, SIZE, SIZE);

    sortRowsDescending(matrix, SIZE, SIZE);

    cout << endl << "Sorted array:" << endl;
    printMatrix(matrix, SIZE, SIZE);

    for (int i = 0; i < SIZE; ++i) {
        delete[] matrix[i];
    }
    delete[] matrix;

    return 0;
}
