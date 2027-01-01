# The fields of mc_configuration in datatypes.h, with the names that VESC Tool gives them.
/^typedef struct/ { n = 0 }
/^\t[A-Za-z].*;/ && !/bms_config|lo_|crc/ {
	name = $0
	sub(/;.*/, "", name)
	sub(/.*[ \t]/, "", name)
	fields[n++] = name
}
/^} mc_configuration;/ {
	for (i = 0; i < n; i++) {
		if (split(fields[i], part, /[][]/) == 1) {
			printf "FIELD(%s, %s)\n", fields[i], fields[i]
		} else {
			for (k = 0; k < part[2]; k++) {
				printf "FIELD(%s__%d, %s[%d])\n", part[1], k, part[1], k
			}
		}
	}
}
