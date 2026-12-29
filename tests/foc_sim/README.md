# FOC simulator

Runs the motor control code of the firmware on a computer, with a simulated board and motor. The files are
compiled as they are, from `mcpwm_foc.c` to `mc_interface.c`. The timer and ADC interrupts run every half PWM
period with the currents that the simulated ADC has sampled, and what they write to the timers switches the
simulated bridge. The configuration is serialized as VESC Tool sends it, stored, and loaded at boot. The motor
detection runs as it does on the board.

All tests on all motors and both boards take about a minute on a recent computer, so they can run after each
change.

## Use

It needs make, awk and gcc or clang, on Linux or macOS.

```sh
cd tests/foc_sim
make                 # ../../build/foc_sim/foc_sim_pronto and foc_sim_duet_xs60
make -j8 test        # All tests on all motors, with both boards
```

There is one program for each board: the Pronto with phase shunts, and the Duet XS60 with low side shunts and
two motors. Both motors of the Duet are the same, and the second one turns in the other direction.

```sh
foc_sim_pronto all                                    # All tests on all motors
foc_sim_pronto fast slow --set foc_observer_type=2    # Another observer
foc_sim_pronto ride --motor skate --mcconf my.xml     # Motor configuration from VESC Tool
foc_sim_pronto hfi/turn --motor skate --trace t.csv   # Signals of this run
foc_sim_pronto fast --sim sag=.1 --sim magnets=.08    # A softer supply and hotter magnets
foc_sim_pronto detect --motor skate,bbshd             # Motor detection against the real values
foc_sim_pronto --help                                 # All tests and options
```

`--set` takes the names that the XML files of VESC Tool have, with numbers for the options. `--sim` changes
the board and the heat of the motor, see [below](#supply-sensors-and-heat).

The other boards of VESC Labs are in `boards.csv`, and [Boards](#boards) has how to use them.

| Tests | |
| --- | --- |
| `fast` | Observer up to the speed where the motor needs `--voltage` times the supply. The default is close to the duty cycle limit |
| `slow` | Observer at low speed, with the current in all directions |
| `fast_v7`, `slow_v7` | The same with sampling in V0 and V7, only on the Pronto. The Duet has no current in its shunts in V7 |
| `fast_ip`, `slow_ip` | The same with sampling in V0 and interpolation |
| `hfi` | LC-HFI from standstill to the handover to the observer |
| `fast/hot`, `slow/hot`, `hfi/hot` | A hot motor, with the calibration of the cold one |
| `fast/mtpa`, `hfi/mtpa`, `hfi/duty` | MTPA and duty control |
| `hfi/idle` | Little current while the rotor turns back and forth, and then all of it at once |
| `hfi/limit`, `hfi/slot` | A new configuration while the motor runs. A current limit must not switch it off, and a calibration value has to be used |
| `hfi/scan` | A current above the absolute limit, which has to stop the motor |
| `start` | Observer from standstill, on a slowly turning rotor, after a stall and through zero speed, with a flywheel. Scored above 4 % of the speed of the fast tests |
| `ride` | A flywheel from standstill to full speed, in both directions |

Each line has the RMS and the largest error of the angle that the current controller used, in electrical degrees
against the rotor, and the largest current over the current limit, without its ripple. The last number is the torque
over that of the commanded current at the right angle. LC-HFI takes a part of the current for the d axis, so it is
lower there at the current limit.

A test passes with an RMS error up to 15 degrees, never more than 60 degrees, no fault, and the torque in the
direction of the command. The time of the LC-HFI tests starts when the firmware has found the angle, for which it has
0.3 s.

## Before and after a change

```sh
foc_sim_pronto all > old.txt
# Change the firmware, make
foc_sim_pronto all --compare old.txt
```

This only shows the tests that have another result, an RMS error that changed by more than 0.2 degrees and 10 %, or a
torque that changed by more than 2 %. The last line has the averages of all tests that passed both times. `--seeds 4`
in both runs tells a change from chance.

Another checkout of the firmware can be built with the same tests: `make ROOT=/path/to/bldc OUT=/tmp/old`

## Known failures

Most motors pass all tests. Some more challenging ones do not yet, such as those with a very high Lq / Ld or little
saliency, and they stay in the tests to show what is missing. `failures/` has the tests that fail, so that `make test`
and the exit code only report new ones. They are marked with `known`, and a test that passes now with `failed before`.
After a change that is better or worse on purpose, `make failures` writes the files again.

LC-HFI fails as `not calibrated` where its calibration did not work, and the files in `calibration/` have the reason.
On motors without saturation that is right, as their poles cannot be told apart.

Some motors are close to the limit, and can fail in other tests with another seed.

## Debugging

A run with a single motor and test stays in one process, so a debugger can stop in the interrupt. `--seed` changes
the start angle, the sensor errors and the noise, and the same seed always gives the same result. `--verbose` shows
what the firmware prints, such as the values at a fault.

## What is simulated

* The bridge with dead time, output capacitance, diodes and resistance, at the times of the timer compares
* The battery, the resistance and the inductance of its cables, and the capacitors of the board with their
  resistance. Both motors of the Duet share them.
* The ADC with 12 bits, noise, gain and offset errors, the filter of the current amplifiers and the sampling
  times, also those of the second motor. The shunts and voltage dividers of the board are scaled to each motor.
* The motor with saturation of both axes and between them, slotting, eddy currents and cogging, see
  [motors/README.md](motors/README.md)
* The higher resistance and the weaker magnets of a hot motor
* Threads that run in simulated time, so all of the firmware between them and the interrupts takes no time

It cannot show whether the interrupt is fast enough. [foc_qemu_bench](../foc_qemu_bench) is for that. Hall sensors,
encoders other than an ideal one on motor 1, temperature sensors and CAN are not simulated either, and the results are no
substitute for a test on a real motor.

## Boards

```sh
make maxim_150                                        # One board of boards.csv, or make boards for all of them
foc_sim_maxim_150 all --real                          # All motors that it has the voltage for
foc_sim_maxim_150 ride --real --motor qs138_90        # One of them
```

A board always brings what its firmware has: the way it samples the currents, its dead time and the number of motors.
Without `--real` everything else is scaled to each motor, so that any motor runs on any board. `make test` does that.

With `--real` the board is as it is built. The resistance and the output charge of its MOSFETs, its capacitors and its
current filters come from `boards.csv`, and the shunts, the voltage dividers and the limits from its hardware header.
Motors that need more voltage than its limit are left out, and the others get no more current than its limit. The
battery and the cables still fit the motor, and the known failures are not used, as they are those of the scaled
boards. The values are typical ones of the parts at 25 degrees, not measured on the boards.

A new board is a new row in `boards.csv`.

## Supply, sensors and heat

`--sim` changes these, and `--help` has the defaults. All of them can be 0 except `capacitors`, so
`--sim sag=0 --sim volt_error=0` gives a constant supply voltage and exact voltage dividers.

| Effect | |
| --- | --- |
| `sag` | Part of the supply voltage that the battery and the cables lose at full load |
| `cable` | Inductance of the cables in uH, for a load of 50 V and 50 A |
| `capacitors` | Time in ms that full load would take to empty the capacitors of the board |
| `esr` | Part of the supply voltage that full load loses in the capacitors, by their resistance |
| `volt_error`, `current_error` | Largest gain error of the voltage dividers and of the current sensors |
| `volt_noise`, `current_noise` | Noise in ADC counts RMS |
| `winding` | Part that the resistance of a hot winding is higher |
| `magnets` | Part of their strength that hot magnets lose. They stay cooler than the winding |
| `work` | Time in ms that a thread works before it sleeps again, 0 by default. The timer thread of the Duet has a period of 1.126 ms with both motors at 30 kHz, which is `work=.126` |

`capacitors` and `esr` do nothing with `--real`, as the board has its own.

The defaults of the supply and the heat are typical values, not measured ones. Full load is the full supply voltage
with the current limit of the motors, and the supply scales with it. At 50 V and 50 A the defaults are 50 mOhm and
1.5 uH for the battery and the cables, and 500 uF with 30 mOhm on the board. The battery also takes current back,
so its voltage rises when a motor brakes.

The errors of the voltage dividers give an offset between the phases, which the firmware finds with its offset
calibration. That takes longer than a test, so the tests start with its result. The error at the input stays.

Hot magnets are weaker everywhere by the same part, as a constant current against them. This takes too much flux from
motors with much saturation, and makes the poles harder to tell apart than they are with interior magnets.

## Calibration

`calibration/` has what the motor detection and the two calibrations of the Saturation Detection package have found
on each motor with each board. The tests use it as VESC Tool would have stored it. It is only needed again after a
change of the detection, the package or the motors:

```sh
make -j8 calibration PKG=/path/to/vesc_pkg
```

`PKG` has to be on a branch with the LC-HFI calibration. The library of the package is built for the computer and
uses the raw drive of the simulated firmware. This takes a few minutes.

The other boards use the calibration of the Pronto or the Duet XS60, whichever has the same kind of shunts. Only the
resistance and the dead time compensation in it depend on the board, and they are changed to fit.

## Files

| | |
| --- | --- |
| `main.c` | Command line, one process for each run, report |
| `tests.c` | The tests, their pass criteria |
| `sim.c`, `rtos.c` | Interrupts, timers and ADC, threads |
| `board.c`, `boards.csv` | Boards as they are built |
| `bridge.c`, `motor.c` | Bridge and motor |
| `config.c`, `calibrate.c`, `package.c` | Configuration, detection and calibration |
| `firmware.c`, `host/` | What the motor control code needs from the rest of the firmware, ChibiOS and the MCU |

A new test is a row in `tests.c` with functions for the current and the speed.
