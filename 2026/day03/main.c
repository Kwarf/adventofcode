#include <stdio.h>

constexpr int GRID_SIZE = 141;

typedef unsigned _BitInt(GRID_SIZE) row_t;

int main(void)
{
    row_t rows[GRID_SIZE] = {0};

    FILE *input = fopen("input.txt", "r");
    char line[GRID_SIZE + 2];
    for (int row = 0; row < GRID_SIZE && fgets(line, sizeof line, input); row++)
    {
        for (int col = 0; col < GRID_SIZE; col++)
        {
            rows[row] |= (row_t)(line[col] == '#') << col;
        }
    }

    int squares = 0;
    for (int edge_len = 1; edge_len < GRID_SIZE; edge_len++)
    {
        for (int top = 0; top + edge_len < GRID_SIZE; top++)
        {
            row_t overlap = rows[top] & rows[top + edge_len];
            squares += __builtin_popcountg(overlap & (overlap >> edge_len));
        }
    }

    printf("The answer to the first part is: %i\n", squares);
}
