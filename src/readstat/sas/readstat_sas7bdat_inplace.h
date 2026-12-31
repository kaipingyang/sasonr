/* sasonr addition to the vendored ReadStat sas7bdat writer (MIT, see
 * ../LICENSE): rows filled in place, page by page, without per-value
 * insert calls. See readstat_sas7bdat_write.c. */
#ifndef READSTAT_SAS7BDAT_INPLACE_H
#define READSTAT_SAS7BDAT_INPLACE_H

#include <stddef.h>
#include <stdint.h>
#include "../readstat.h"

#ifdef __cplusplus
extern "C" {
#endif

typedef int (*readstat_sas7bdat_fill_t)(void *user, char *dest, size_t row_length,
        int64_t first_row, int64_t row_count);

readstat_error_t readstat_sas7bdat_write_rows_inplace(readstat_writer_t *writer,
        readstat_sas7bdat_fill_t fill, void *user, int *fill_status);

size_t readstat_sas7bdat_phys_offset(readstat_writer_t *writer, int i);

#ifdef __cplusplus
}
#endif

#endif
