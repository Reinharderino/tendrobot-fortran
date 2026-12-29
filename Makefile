# Build inside the dev image:  docker run --rm -v "$PWD":/src -w /src tendrobot-fortran-dev make
FC      = gfortran
DAVE    ?= third_party/libdave
FFLAGS  ?= -O2 -g -fopenmp -ffree-line-length-none -fimplicit-none -Wall -Wno-unused-dummy-argument \
           -Wno-maybe-uninitialized -Wno-surprising -fstack-protector-strong -D_FORTIFY_SOURCE=2
LDLIBS  = -lcurl -lopus -lcrypto -L$(DAVE)/lib -ldave -Wl,-rpath,'$$ORIGIN/../lib'
B       = build

MODS = sys strs json timeutil config equalizer effects logx libs voicecrypto net discord cache state procs voice audio ui player commands gateway main
OBJS = $(addprefix $(B)/,$(addsuffix .o,$(MODS)))

all: $(B)/tendrobot

$(B)/%.o: src/%.f90 | $(B)
	$(FC) $(FFLAGS) -J$(B) -c $< -o $@

$(B):
	mkdir -p $(B)

# module dependency order
$(B)/strs.o: $(B)/sys.o
$(B)/json.o: $(B)/strs.o
$(B)/timeutil.o: $(B)/sys.o $(B)/strs.o
$(B)/config.o: $(B)/strs.o $(B)/sys.o
$(B)/logx.o: $(B)/timeutil.o $(B)/json.o $(B)/config.o
$(B)/voicecrypto.o: $(B)/libs.o
$(B)/net.o: $(B)/libs.o $(B)/sys.o $(B)/strs.o $(B)/timeutil.o
$(B)/discord.o: $(B)/net.o $(B)/json.o $(B)/logx.o
$(B)/cache.o: $(B)/json.o
$(B)/effects.o: $(B)/equalizer.o
$(B)/state.o: $(B)/net.o $(B)/cache.o $(B)/equalizer.o $(B)/effects.o
$(B)/procs.o: $(B)/state.o $(B)/timeutil.o
$(B)/voice.o: $(B)/state.o $(B)/logx.o $(B)/voicecrypto.o
$(B)/audio.o: $(B)/state.o $(B)/procs.o $(B)/voicecrypto.o $(B)/logx.o
$(B)/ui.o: $(B)/equalizer.o $(B)/effects.o $(B)/state.o $(B)/json.o $(B)/timeutil.o $(B)/config.o
$(B)/player.o: $(B)/audio.o $(B)/ui.o $(B)/discord.o $(B)/voice.o
$(B)/commands.o: $(B)/player.o $(B)/procs.o
$(B)/gateway.o: $(B)/voice.o $(B)/cache.o
$(B)/main.o: $(B)/gateway.o $(B)/commands.o $(B)/audio.o

$(B)/tendrobot: $(OBJS)
	$(FC) $(FFLAGS) $^ -o $@ $(LDLIBS)

$(B)/test_base: tests/test_base.f90 $(filter-out $(B)/main.o,$(OBJS))
	$(FC) $(FFLAGS) -I$(B) $^ -o $@ $(LDLIBS)

test: $(B)/test_base
	LD_LIBRARY_PATH=$(DAVE)/lib ./$(B)/test_base

clean:
	rm -rf $(B)

.PHONY: all test clean

$(B)/test_audio: tests/test_audio.f90 $(filter-out $(B)/main.o,$(OBJS))
	$(FC) $(FFLAGS) -I$(B) $^ -o $@ $(LDLIBS)
