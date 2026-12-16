# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
CC ?= cc
PW_CFLAGS ?= $(shell pkg-config --cflags libpipewire-0.3)
PW_LIBS ?= $(shell pkg-config --libs libpipewire-0.3)
CFLAGS ?= -O2 -Wall -Wextra

mp64-pw-capture: pipewire_capture.c
	$(CC) $(CPPFLAGS) $(CFLAGS) $(PW_CFLAGS) $< $(LDFLAGS) $(PW_LIBS) -lm -o $@
