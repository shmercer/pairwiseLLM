.PHONY: all clean

# Remove any previous helper before compiling for this installation.
all: clean
	$(CC) $(CPPFLAGS) $(CFLAGS) $(LDFLAGS) -o pairwisellm-exec backend-exec.c retained-read.c

clean:
	rm -f pairwisellm-exec
