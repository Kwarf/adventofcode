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

    int part_one = 0;
    int part_two = 0;
    for (int dx = 1; dx < GRID_SIZE; dx++)
    {
        for (int dy = 0; dx + dy < GRID_SIZE; dy++)
        {
            for (int top = 0; top + dx + dy < GRID_SIZE; top++)
            {
                int n = __builtin_popcountg((rows[top] >> dy) & (rows[top + dy] >> (dx + dy)) & rows[top + dx] & (rows[top + dx + dy] >> dx));
                part_two += n;
                if (dy == 0)
                {
                    part_one += n;
                }
            }
        }
    }

    printf("The answer to the first part is: %i\n", part_one);
    printf("The answer to the second part is: %i\n", part_two);
}
