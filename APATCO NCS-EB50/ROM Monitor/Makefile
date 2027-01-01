# Common set of macros to enable Linux versus Windows portability.
ifeq ($(OS),Windows_NT)
    / = $(strip \)
    CA65 = "%HOMEPATH%\cc65-snapshot-win32\bin\ca65.exe"
    DA65 = "%HOMEPATH%\cc65-snapshot-win32\bin\da65.exe"
    LD65 = "%HOMEPATH%\cc65-snapshot-win32\bin\ld65.exe"
    PY65MON = "%HOMEPATH%\AppData\Local\Programs\Python\Python311\Scripts\py65mon"
    PYTHON = "C:\Users\mheer\AppData\Local\Python\bin\python.exe"
    65816S = "%HOMEPATH%\Documents\git\65816\tools\65816S.exe"
    SREC_CAT = "C:\Program Files\srecord\bin\srec_cat.exe"
    RM = del /f /q
    RMDIR = rmdir /s /q
    SEP =\\
    SHELL_EXT = bat
    TOUCH = type nul >
else
    / = /
    OPHIS = ~/Ophis-2.1/ophis
    PY65MON = ~/.local/bin/py65mon
    PYTHON = python3
    RM = rm -f
    RMDIR = rm -rf
    SHELL_EXT = sh
    TOUCH = touch
endif

CFG     = rom.cfg
CPU     = 65C02
TARGET  = image.bin
OBJS    = image.o

.PHONY: all clean

all: image.s $(TARGET)

image.s: image.65p rom.info
	$(DA65) -i rom.info
	$(PYTHON) compact.py image.s

$(TARGET): $(OBJS) $(CFG)
	$(LD65) -C $(CFG) -m $(basename $@).map -o $@ $(OBJS)

%.o: %.s
	$(CA65) --cpu $(CPU) -l $(basename $@).lst -o $@ $<

test:
	cmp rom.bin rebuilt.bin && echo identical

clean:
	$(RM) $(OBJS) $(TARGET) image.s
