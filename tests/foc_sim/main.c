#include "sim.h"
#include "calibrate.h"
#include "tests.h"
#include <math.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/wait.h>
#include <unistd.h>

// One test or measurement of one motor. The firmware keeps its state in static variables, so each run has
// a process of its own and leaves its result in shared memory.
typedef void (*measure_t)(const motor_t *m, const options_t *o, char *text, size_t size);

typedef struct {
	const test_t *test;
	measure_t measure; // Instead of a test
	motor_t motor;
	uint32_t seed;
	pid_t pid;
	bool done;
	result_t result[SIM_MOTORS];
	char text[800];
} job_t;

static options_t m_options = {.voltage = .54, .seed = 1};
static const char *m_motors = "all";
static char *m_known, *m_old; // Rows of the failures, and of the run to compare with
static int m_seeds = 1, m_processes;

static void usage(void) {
	printf("usage: foc_sim_%s <test>... [options]\n\n"
			"Runs the FOC code of the firmware on a simulated board and motor. A test is a name from\n"
			"the list, the part before the slash for all of its kind, or all.\n\n", BOARD);
	const test_t *t;
	for (int i = 0; (t = test_get(i)); i++) {
		printf("  %-14s %s\n", test_name(t), test_help(t));
	}
	printf("  %-14s %s\n  %-14s %s\n\n", "detect", "Motor detection of the firmware against the values of the motor",
			"calibrate", "Detection and calibrations as a row of the calibration file, see README.md");
	printf("  --motor <name>[,<name>...]  Motors of motors/motors.csv, default all\n"
			"  --real                      The board as it is built, instead of one that fits each motor\n"
			"  --set <parameter>=<number>  Set a parameter of the motor configuration\n"
			"  --sim <effect>=<number>     Change the board or the heat of the motor, see below\n"
			"  --mcconf <file>             Motor configuration saved with VESC Tool\n"
			"  --voltage <part>            Part of the input voltage that the motor needs at the highest\n"
			"                              speed of the fast tests, default %g. The duty cycle limit of\n"
			"                              95 %% is at .548 and overmodulation starts at .577\n"
			"  --seed <number>             Rotor angle, sensor errors and noise, default %u\n"
			"  --seeds <number>            Repeat the tests with this many seeds\n"
			"  --compare <file>            Show what has changed since an earlier run, with its output\n"
			"  --trace <file>              Write the signals of the first motor to a CSV file\n"
			"  --package <file>            Shared library of the package, for calibrate\n"
			"  --jobs <number>             Processes, default one per core\n"
			"  --verbose                   Show the messages of the firmware, such as the values at a fault\n"
			"  --list                      Show the motors\n",
			m_options.voltage, m_options.seed);
	printf("\nEffects for --sim and their defaults:\n\n");
	sim_print_effects();
}

static void list_motors(void) {
	printf("%-14s %8s %9s %9s %8s %5s %8s %6s\n", "motor", "R mOhm", "Ld uH", "Lq uH", "flux mWb", "poles", "current", "bus");
	for (int i = 0; i < motor_count(); i++) {
		motor_t m = motor_get(i);
		printf("%-14s %8.4g %9.5g %9.6g %8.4g %5d %6.4g A %4.4g V\n", m.name, m.r * 1e3, m.ld * 1e6, m.lq * 1e6,
				m.flux * 1e3, 2 * m.pairs, m.current, m.bus);
	}
}

static void fail(const char *what, const char *arg) {
	fprintf(stderr, "%s %s\n", what, arg);
	exit(2);
}

// Whether the motor runs on this board
static bool fits(int motor) {
	return !sim_board || motor_get(motor).bus <= sim_board->voltage;
}

static bool selected(const char *name, const char *test) {
	size_t n = strlen(test);
	return !strcmp(test, "all") || (!strncmp(name, test, n) && (!name[n] || name[n] == '/'));
}

static void execute(job_t *j) {
	options_t o = m_options;
	o.seed = j->seed;
	if (j->measure) {
		j->measure(&j->motor, &o, j->text, sizeof(j->text));
	} else {
		test_run(j->test, &j->motor, &o, j->result);
	}
	j->done = true;
}

static void start(job_t *j) {
	fflush(stdout);
	pid_t pid = fork();
	if (!pid) {
		execute(j);
		exit(0);
	}
	j->pid = pid;
}

typedef struct {
	double sum;
	int num;
} mean_t;

typedef struct {
	int rows, passed, known, overcurrent;
	// Of the passed ones
	mean_t error, torque;
	double worst;
	// Compared with the old run, for those that passed in both
	int better, worse, missing;
	mean_t error_old, error_new, torque_old, torque_new;
} total_t;

static void add(mean_t *m, double x) {
	if (!isnan(x)) {
		m->sum += x;
		m->num++;
	}
}

static double mean(mean_t m) {
	return m.sum / fmax(1., m.num);
}

// Returns the file after a line feed, or only that when it is not there
static char *read_rows(const char *path) {
	FILE *f = fopen(path, "r");
	long size = 0;
	if (f) {
		fseek(f, 0, SEEK_END);
		size = ftell(f);
		rewind(f);
	}
	char *rows = calloc(1, size + 2);
	*rows = '\n';
	if (f) {
		size = fread(rows + 1, 1, size, f);
		fclose(f);
	}
	return rows;
}

// Returns what comes after this start of a row, or NULL
static const char *find_row(const char *rows, const char *start) {
	char line[80];
	int n = snprintf(line, sizeof(line), "\n%s", start);
	const char *row = strstr(rows, line);
	return row ? row + n : NULL;
}

// The columns have a dash without a value
static double number(const char *text) {
	return strcmp(text, "-") ? atof(text) : NAN;
}

// Returns whether the result differs from that of the old run, and writes the old one to text
static bool compare(const result_t *r, const char *start, total_t *total, char *text, size_t size) {
	const char *row = find_row(m_old, start);
	char rms[16], torque[16], stop[40];
	if (!row || sscanf(row, "%15s %*s %*s %15s %39[^,\n]", rms, torque, stop) != 3) {
		total->missing++;
		return false;
	}
	const char *now = r->stop ? r->stop : "ok";
	const double old = number(rms), change = r->rms - old, gain = r->torque - number(torque);
	bool ok = !strcmp(stop, "ok"), better = !ok && !r->stop, worse = ok && r->stop;
	if (ok && !r->stop) {
		add(&total->error_old, old);
		add(&total->error_new, r->rms);
		add(&total->torque_old, number(torque));
		add(&total->torque_new, r->torque);
		worse = change > .2 + .1 * old || gain < -.02;
		better = !worse && (change < -.2 - .1 * old || gain > .02);
	}
	total->better += better;
	total->worse += worse;
	snprintf(text, size, "  %s, was %s %s %s", better ? "better" : worse ? "worse" : "different", rms, torque, stop);
	return better || worse || strcmp(stop, now);
}

static void report(const job_t *j, total_t *total) {
	for (int i = 0; i < SIM_MOTORS; i++) {
		result_t r = j->result[i];
		if (!j->done) {
			r = (result_t){.stop = "crashed", .rms = NAN, .torque = NAN};
		}
		total->rows++;
		total->overcurrent += r.stop && !strcmp(r.stop, "ABS_OVER_CURRENT");
		if (!r.stop) {
			total->passed++;
			add(&total->error, r.rms);
			add(&total->torque, r.torque);
			total->worst = fmax(total->worst, r.worst);
		}

		char row[64], old[100] = "";
		int n = snprintf(row, sizeof(row), "%-14s %-14s ", j->motor.name, test_name(j->test));
		if (SIM_MOTORS > 1) {
			n += snprintf(row + n, sizeof(row) - n, "%5d ", i + 1);
		}
		bool known = find_row(m_known, row);
		total->known += r.stop && known;
		if (m_seeds > 1) {
			snprintf(row + n, sizeof(row) - n, "%5u ", j->seed);
		}
		if (m_old && !compare(&r, row, total, old, sizeof(old))) {
			continue;
		}

		printf("%s", row);
		if (r.rms >= 0.) {
			printf("%7.2f %7.1f %6.2f ", r.rms, r.worst, r.peak);
		} else {
			printf("%7s %7s %6s ", "-", "-", "-");
		}
		if (isnan(r.torque)) {
			printf("%7s  ", "-");
		} else {
			printf("%7.3f  ", r.torque);
		}
		printf("%s%s%s\n", r.stop ? r.stop : "ok", !known ? "" : r.stop ? ", known" : ", failed before", old);
	}
}

// Runs the jobs and reports them in their order
static void run(job_t *jobs, int num, total_t *total) {
	int started = 0, running = 0, shown = 0;
	if (num == 1) {
		// In this process, for a debugger
		execute(jobs);
		started = 1;
	}
	while (shown < num) {
		while (running < m_processes && started < num) {
			start(&jobs[started++]);
			running++;
		}
		pid_t pid = num > 1 ? wait(NULL) : -1;
		for (int i = shown; i < started; i++) {
			if (jobs[i].pid == pid) {
				jobs[i].pid = 0;
				running--;
			}
		}
		for (; shown < started && !jobs[shown].pid; shown++) {
			if (jobs[shown].measure) {
				printf("%s", jobs[shown].done ? jobs[shown].text : "crashed\n");
			} else {
				report(&jobs[shown], total);
			}
		}
	}
}

static int run_tests(job_t *jobs, int num) {
	printf("%-14s %-14s ", "motor", "test");
	if (SIM_MOTORS > 1) {
		printf("%5s ", "side");
	}
	if (m_seeds > 1) {
		printf("%5s ", "seed");
	}
	printf("%7s %7s %6s %7s\n", "rms deg", "worst", "peak", "torque");
	total_t total = {0};
	run(jobs, num, &total);
	int failed = total.rows - total.passed - total.known;
	printf("\n%s: %d of %d passed, ", BOARD, total.passed, total.rows);
	if (m_known[1]) {
		printf("%d known failures, %d new failures, ", total.known, failed);
	}
	printf("%d overcurrent stops.\n"
			"The passed ones have an angle error of %.2f degrees RMS on average and %.1f at most, and a torque of %.3f.\n",
			total.overcurrent, mean(total.error), total.worst, mean(total.torque));
	if (m_old) {
		printf("%d better and %d worse. Those that passed both times have %.2f degrees RMS on average, was %.2f, and a "
				"torque of %.3f, was %.3f.\n", total.better, total.worse, mean(total.error_new), mean(total.error_old),
				mean(total.torque_new), mean(total.torque_old));
	}
	if (total.missing) {
		printf("%d are not in the old run.\n", total.missing);
	}
	return failed ? 1 : 0;
}

int main(int argc, char **argv) {
	const char *tests[argc], *set[argc], *trace = NULL;
	int test_num = 0;
	m_options.set = set;
	m_processes = sysconf(_SC_NPROCESSORS_ONLN);
	for (int i = 1; i < argc; i++) {
		const char *a = argv[i];
		if (*a != '-') {
			tests[test_num++] = a;
			continue;
		}
		if (!strcmp(a, "--list")) {
			list_motors();
			return 0;
		}
		if (!strcmp(a, "--verbose")) {
			sim_verbose = true;
			continue;
		}
		if (!strcmp(a, "--real")) {
			static board_t board;
			board = board_get();
			sim_board = &board;
			continue;
		}
		if (!strcmp(a, "--help") || ++i == argc) {
			usage();
			return 0;
		}
		const char *value = argv[i];
		if (!strcmp(a, "--motor")) {
			m_motors = value;
		} else if (!strcmp(a, "--set")) {
			set[m_options.set_num++] = value;
		} else if (!strcmp(a, "--sim")) {
			char name[32];
			double number;
			if (sscanf(value, "%31[^=]=%lf", name, &number) != 2 || !sim_set(name, number)) {
				fail("Not an effect:", value);
			}
		} else if (!strcmp(a, "--mcconf")) {
			m_options.xml = value;
		} else if (!strcmp(a, "--voltage")) {
			m_options.voltage = atof(value);
		} else if (!strcmp(a, "--seed")) {
			m_options.seed = atoi(value);
		} else if (!strcmp(a, "--seeds")) {
			m_seeds = atoi(value);
		} else if (!strcmp(a, "--compare")) {
			m_old = read_rows(value);
			if (!m_old[1]) {
				fail("Cannot read", value);
			}
		} else if (!strcmp(a, "--trace")) {
			trace = value;
		} else if (!strcmp(a, "--package")) {
			m_options.package = value;
		} else if (!strcmp(a, "--jobs")) {
			m_processes = atoi(value);
		} else {
			fail("Unknown option", a);
		}
	}
	if (!test_num || m_seeds < 1 || m_processes < 1) {
		usage();
		return 2;
	}

	// Exits when the options are not valid
	mc_configuration conf;
	test_configure(&conf, &m_options);

	int motors[motor_count()], motor_num = 0;
	if (!strcmp(m_motors, "all")) {
		for (int i = 0; i < motor_count(); i++) {
			motors[motor_num] = i;
			motor_num += fits(i);
		}
	} else {
		char *names = strdup(m_motors);
		for (char *name = strtok(names, ","); name; name = strtok(NULL, ",")) {
			int num = motor_find(name);
			if (num < 0 || motor_num == motor_count()) {
				fail("Unknown motor", name);
			}
			if (!fits(num)) {
				fail("The board does not have the voltage for", name);
			}
			motors[motor_num++] = num;
		}
		free(names);
	}

	measure_t measure = !strcmp(tests[0], "detect") ? detect_run : !strcmp(tests[0], "calibrate") ? calibrate_run : NULL;
	if (measure) {
		test_num = 0;
	}
	int max = 0;
	while (test_get(max)) {
		max++;
	}
	const test_t *chosen[max];
	int chosen_num = 0;
	for (int k = 0; k < test_num; k++) {
		int before = chosen_num;
		for (int i = 0; i < max && chosen_num < max; i++) {
			if (selected(test_name(test_get(i)), tests[k])) {
				chosen[chosen_num++] = test_get(i);
			}
		}
		if (chosen_num == before) {
			fail("Unknown test", tests[k]);
		}
	}

	chosen_num = measure ? 1 : chosen_num;
	int num = motor_num * chosen_num * m_seeds;
	if (trace) {
		if (num > 1) {
			fail("--trace needs a single motor and test", "");
		}
		sim_trace(trace);
	}
	job_t *jobs = mmap(NULL, num * sizeof(job_t), PROT_READ | PROT_WRITE, MAP_SHARED | MAP_ANONYMOUS, -1, 0);
	if (jobs == MAP_FAILED) {
		fail("Out of memory", "");
	}
	for (int i = 0; i < num; i++) {
		jobs[i].motor = motor_get(motors[i / m_seeds / chosen_num]);
		if (sim_board) {
			jobs[i].motor.current = fmin(jobs[i].motor.current, sim_board->current);
		}
		jobs[i].measure = measure;
		jobs[i].test = measure ? NULL : chosen[i / m_seeds % chosen_num];
		jobs[i].seed = m_options.seed + i % m_seeds;
	}
	if (measure) {
		if (measure == detect_run) {
			detect_header();
		} else {
			calibrate_header();
		}
		run(jobs, num, NULL);
		return 0;
	}
	m_known = read_rows(sim_board ? "" : SIM_DIR "/failures/" BOARD ".txt");
	return run_tests(jobs, num);
}
