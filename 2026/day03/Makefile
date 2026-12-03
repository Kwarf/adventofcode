CC := clang
CFLAGS := -std=c23 -O2 -march=native -Wall -Wextra
TARGET := day03

.PHONY: all run clean

all: $(TARGET)

$(TARGET): main.c
	$(CC) $(CFLAGS) -o $@ $<

run: $(TARGET)
	./$(TARGET)

clean:
	rm -f $(TARGET)
