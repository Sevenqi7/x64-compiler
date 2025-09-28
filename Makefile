SRCS = $(shell find ./src/main -name "*.scala")
TARGET = cigrid

all: $(SRCS)
	cs launch scala-cli -- --power package $(SRCS) -f -o $(TARGET)

run: all
	./$(TARGET)

asm: ./test.asm
	nasm -felf64 test.asm
	gcc -no-pie test.o -g -o test.out
	./test.out

clean:
	rm -rf $(TARGET) classes
