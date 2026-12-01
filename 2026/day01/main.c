#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include <gb/gb.h>
#include <gbdk/incbin.h>

INCBIN(input, "input.txt")
INCBIN_EXTERN(input)

#define NUMBER_COUNT 1000
static uint16_t counts[NUMBER_COUNT];

static uint16_t take_most_common(void)
{
    uint16_t n = 0;
    for (uint16_t i = 0; i < NUMBER_COUNT; i++)
    {
        if (counts[i] > counts[n])
        {
            n = i;
        }
    }
    counts[n] = 0;
    return n;
}

static uint16_t take_least_common(void)
{
    uint16_t n = 0;
    for (uint16_t i = 0; i < NUMBER_COUNT; i++)
    {
        if (counts[i] && (!counts[n] || counts[i] < counts[n]))
        {
            n = i;
        }
    }
    counts[n] = 0;
    return n;
}

static uint32_t part_one(void)
{
    return (uint32_t)take_most_common() * take_most_common() * take_most_common();
}

static uint32_t part_two(void)
{
    return (uint32_t)take_least_common() * take_least_common() * take_least_common();
}

void main(void)
{
    const uint8_t *p = input;
    const uint8_t *const end = input + INCBIN_SIZE(input);
    while (p != end)
    {
        uint16_t n = 0;
        while (p != end && *p != '\n')
        {
            n = n * 10 + (*p++ - '0');
        }
        if (p != end)
        {
            p++;
        }
        counts[n]++;
    }

    printf("The answer to the\nfirst part is:\n");
    char digits[11];
    ultoa(part_one(), digits, 10);
    puts(digits);

    printf("\nThe answer to the\nsecond part is:\n");
    ultoa(part_two(), digits, 10);
    puts(digits);

    while (1)
    {
        vsync();
    }
}
