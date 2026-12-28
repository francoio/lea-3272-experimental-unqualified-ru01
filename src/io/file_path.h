#ifndef LEA_FILE_PATH_H
#define LEA_FILE_PATH_H

#include <stddef.h>
#include <stdio.h>

/* .C supplies native-locale strings. On Windows, use UTF-8 internally so
   ASCII separators and suffixes can be identified without splitting a
   multibyte character. All returned strings live for the R call. */
char *lea_path_argument(char **argument, const char *name, int allow_empty);
size_t lea_path_capacity(size_t length, size_t suffix);
size_t lea_path_stem(const char *path);
char *lea_path_append(const char *path, size_t length, const char *suffix);
int lea_path_fits(const char *path);
int lea_path_target(const char *path, int allow_existing);
void lea_distinct_paths(const char *const *paths, size_t count, const char *message);

#ifdef _WIN32
FILE *lea_fopen(const char *path, const char *mode);
FILE *lea_fopen_exclusive(const char *path, int *close_error, int *remove_error);
#else
#define lea_fopen fopen
static inline FILE *lea_fopen_exclusive(const char *path, int *close_error,
                                       int *remove_error)
{
        (void)close_error;
        (void)remove_error;
        return lea_fopen(path, "wx");
}
#endif

FILE *lea_fopen_staging(const char *path, const char *staging, int *existing,
                        int *close_error, int *remove_error);
int lea_prepare_output_replacement(const char *path, FILE *staging, int *close_error);
int lea_remove_output(const char *path);
int lea_publish_output(const char *from, const char *to, int existing);

#endif
