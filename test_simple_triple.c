int m1 = 2;
int n2 = 3;
int n1 = 4;

int main() {
    int i = 0;
    int j = 0;
    int k = 0;
    int sum = 0;
    
    // 三层循环：最外层i，中间层j，最内层k
    while (i < m1) {
        j = 0;
        while (j < n2) {
            k = 0;
            while (k < n1) {
                sum = sum + 1;
                k = k + 1;
            }
            j = j + 1;
        }
        i = i + 1;
    }
    
    return sum;
}
