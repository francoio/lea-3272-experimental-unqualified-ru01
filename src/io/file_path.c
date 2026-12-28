#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif
#include <R.h>
#include <Rinternals.h>
#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

#include "file_path.h"

#ifdef _WIN32
#include <io.h>
#include <windows.h>
#include <wchar.h>
#include <R_ext/Riconv.h>

/* Upper bound on Windows file paths in UTF-16 code units, including NUL.
   The CRT and filesystem can impose lower limits. */
enum { windows_path_capacity = 32768 };
#else
#include <unistd.h>
#include <wchar.h>
#include <wctype.h>
#if defined(__APPLE__)
#include <CoreFoundation/CFString.h>
#include <sys/attr.h>
#include <sys/mount.h>
#include <sys/stdio.h>
#elif defined(__linux__)
#include <linux/fs.h>
#include <linux/magic.h>
#include <sys/ioctl.h>
#include <sys/vfs.h>
#include <sys/syscall.h>
#include <sys/xattr.h>
#endif
#endif

size_t lea_path_capacity(size_t length, size_t suffix)
{
        /* Also keep pointer differences representable. */
        const size_t limit = PTRDIFF_MAX;
        return length >= limit || suffix >= limit - length ?
                0 : length + suffix + 1;
}

char *lea_path_argument(char **argument, const char *name, int allow_empty)
{
        if (!argument || !*argument || (!allow_empty && !**argument))
                error("%s requires a non-empty filename.", name);

#ifdef _WIN32
        if (**argument) {
                size_t input_left = strlen(*argument);
                /* A decoded code point takes at most four UTF-8 bytes. */
                if (input_left >= windows_path_capacity * 4U)
                        error("%s exceeds Windows path capacity.", name);
                size_t output_left = 4 * input_left;
                char *path = R_alloc(output_left + 1, 1);
                char *destination = path;
                const char *source = *argument;
                void *conversion = Riconv_open("UTF-8", "");
                if (conversion == (void *) -1)
                        error("Unable to initialize filename encoding conversion.");
                size_t status = Riconv(conversion, &source, &input_left,
                                       &destination, &output_left);
                Riconv_close(conversion);
                if (status != 0 || input_left != 0)
                        error("%s cannot be represented as a Windows filename.", name);
                *destination = '\0';
                if (!lea_path_fits(path))
                        error("%s exceeds Windows path capacity: %s", name, path);
                return path;
        }
#endif
        return *argument;
}

int lea_path_fits(const char *path)
{
#ifdef _WIN32
        int units = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS,
                                        path, -1, NULL, 0);
        return units > 0 && units <= windows_path_capacity;
#else
        (void) path;
        return 1;
#endif
}

size_t lea_path_stem(const char *path)
{
        const char *dot = strrchr(path, '.');
        const char *sep = strrchr(path, '/');
#ifdef _WIN32
        const char *backslash = strrchr(path, '\\');
        if (backslash && (!sep || sep < backslash))
                sep = backslash;
#endif
        return dot && (!sep || sep < dot) ? (size_t) (dot - path) : strlen(path);
}

char *lea_path_append(const char *path, size_t length, const char *suffix)
{
        size_t capacity = lea_path_capacity(length, strlen(suffix));
        if (!capacity)
                error("Filename exceeds allocation limits.");
        char *result = R_alloc(capacity, 1);
        memcpy(result, path, length);
        memcpy(result + length, suffix, capacity - length);
        if (!lea_path_fits(result))
                error("Generated filename exceeds Windows path capacity: %s", result);
        return result;
}

#ifdef _WIN32
FILE *lea_fopen(const char *path, const char *mode)
{
        wchar_t wide_path[windows_path_capacity];
        const wchar_t *wide_mode = mode[0] == 'w' ? L"w" :
                mode[1] == 'b' ? L"rb" : L"r";
        if (!MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, path, -1,
                                 wide_path, windows_path_capacity)) {
                errno = EINVAL;
                return NULL;
        }
        return _wfopen(wide_path, wide_mode);
}

FILE *lea_fopen_exclusive(const char *path, int *close_error, int *remove_error)
{
        wchar_t wide[windows_path_capacity];
        if (!MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, path, -1,
                                 wide, windows_path_capacity)) {
                errno = EINVAL;
                return NULL;
        }
        /* MSVCRT does not enforce the stdio 'x' modifier. The descriptor
           uses the default translation mode, as for the original "w". */
        int fd = _wopen(wide, _O_WRONLY | _O_CREAT | _O_EXCL,
                        _S_IREAD | _S_IWRITE);
        if (fd < 0)
                return NULL;
        FILE *file = _fdopen(fd, "w");
        if (!file) {
                int code = errno;
                if (_close(fd) != 0)
                        *close_error = errno;
                if (_wremove(wide) != 0)
                        *remove_error = errno;
                errno = code;
        }
        return file;
}
#endif

/* A new destination retains ordinary creation permissions. A replacement
   must never be opened with those permissions, even for an empty file:
   a descriptor obtained before chmod could still read subsequent writes. */
FILE *lea_fopen_staging(const char *path, const char *staging, int *existing,
                        int *close_error, int *remove_error)
{
        *existing = 0;
#ifdef _WIN32
        wchar_t wide[windows_path_capacity];
        if (!MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, path, -1,
                                 wide, windows_path_capacity)) {
                errno = EINVAL;
                return NULL;
        }
        if (GetFileAttributesW(wide) == INVALID_FILE_ATTRIBUTES &&
            GetLastError() == ERROR_FILE_NOT_FOUND)
                return lea_fopen_exclusive(staging, close_error, remove_error);
        /* A default DACL on the neighbor cannot establish equivalence. */
        *existing = 1;
        errno = EACCES;
        return NULL;
#else
        struct stat target;
        if (lstat(path, &target) != 0) {
                if (errno != ENOENT)
                        return NULL;
                return lea_fopen_exclusive(staging, close_error, remove_error);
        }
        *existing = 1;
        int fd = open(staging, O_WRONLY | O_CREAT | O_EXCL | O_CLOEXEC, 0);
        if (fd < 0)
                return NULL;
        FILE *file = fdopen(fd, "w");
        if (!file) {
                int code = errno;
                if (close(fd) != 0)
                        *close_error = errno;
                if (unlink(staging) != 0)
                        *remove_error = errno;
                errno = code;
        }
        return file;
#endif
}

#if defined(__APPLE__) || defined(__linux__)
/* Only admit local files whose access policy can be checked on the open
   descriptor. Checking the neighbor also catches inherited access ACLs. */
static int ordinary_access_type(int fd, struct stat *info, int directory)
{
        struct statfs fs;
        if (fstatfs(fd, &fs) != 0)
                return errno;
#ifdef __APPLE__
        if (!(fs.f_flags & MNT_LOCAL) || (fs.f_flags & MNT_IGNORE_OWNERSHIP) ||
            strcmp(fs.f_fstypename, "apfs") != 0)
                return ENOTSUP;
        filesec_t security = filesec_init();
        if (!security)
                return ENOMEM;
        int acl = 0, mode = 0;
        int code = 0;
        if (fstatx_np(fd, info, security) != 0 ||
            filesec_query_property(security, FILESEC_MODE, &mode) != 0 ||
            filesec_query_property(security, FILESEC_ACL, &acl) != 0)
                code = errno ? errno : EIO;
        else if (!mode || acl || info->st_flags)
                code = EACCES;
        filesec_free(security);
        if (code)
                return code;
#else
        if (fs.f_type != EXT4_SUPER_MAGIC && fs.f_type != XFS_SUPER_MAGIC &&
            fs.f_type != BTRFS_SUPER_MAGIC && fs.f_type != TMPFS_MAGIC)
                return ENOTSUP;
        if (fstat(fd, info) != 0)
                return errno;
        /* Reject access ACLs and other extended policies (e.g. labels).
           No libacl dependency or attempt to interpret or copy them. */
        if (fgetxattr(fd, "system.posix_acl_access", NULL, 0) >= 0)
                return EACCES;
        if (errno != ENODATA)
                return errno;
        ssize_t size = flistxattr(fd, NULL, 0);
        if (size < 0)
                return errno;
        if (size)
                return EACCES;
#endif
        if (!(directory ? S_ISDIR(info->st_mode) : S_ISREG(info->st_mode)) ||
            (info->st_mode & 07000))
                return EACCES;
        return 0;
}

static int ordinary_access(int fd, struct stat *info)
{
        return ordinary_access_type(fd, info, 0);
}

static int protect_replacement(int target, int staging)
{
        struct stat prior, next;
        int code = ordinary_access(target, &prior);
        if (!code)
                code = ordinary_access(staging, &next);
        if (code)
                return code;
        if (prior.st_uid != geteuid() || prior.st_uid != next.st_uid ||
            prior.st_gid != next.st_gid || prior.st_dev != next.st_dev ||
            next.st_nlink != 1 || (next.st_mode & 0777))
                return EACCES;
        if (fchmod(staging, prior.st_mode & 0777) != 0)
                return errno;
        code = ordinary_access(staging, &next);
        if (code)
                return code;
        if (prior.st_uid != next.st_uid || prior.st_gid != next.st_gid ||
            prior.st_mode != next.st_mode)
                return EACCES;
        return 0;
}
#endif

int lea_prepare_output_replacement(const char *path, FILE *staging, int *close_error)
{
#if defined(__APPLE__) || defined(__linux__)
        int fd = open(path, O_WRONLY | O_NONBLOCK | O_NOFOLLOW | O_CLOEXEC);
        if (fd < 0)
                return errno;
        int code = protect_replacement(fd, fileno(staging));
        if (close(fd) != 0) {
                if (code)
                        *close_error = errno;
                else
                        code = errno;
        }
        return code;
#else
        (void)path;
        (void)staging;
        (void)close_error;
        return EACCES;
#endif
}

/* These calls are used from native cleanup. They do not call R. */
int lea_remove_output(const char *path)
{
#ifdef _WIN32
        wchar_t wide[windows_path_capacity];
        if (!MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, path, -1,
                                 wide, windows_path_capacity))
                return (int)GetLastError();
        return DeleteFileW(wide) ? 0 : (int)GetLastError();
#else
        return remove(path) == 0 ? 0 : errno;
#endif
}

int lea_publish_output(const char *from, const char *to, int existing)
{
#ifdef _WIN32
        wchar_t wide_from[windows_path_capacity], wide_to[windows_path_capacity];
        if (!MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, from, -1,
                                 wide_from, windows_path_capacity) ||
            !MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, to, -1,
                                 wide_to, windows_path_capacity))
                return (int)GetLastError();
        (void)existing;
        return MoveFileExW(wide_from, wide_to, 0) ? 0 : (int)GetLastError();
#else
        if (existing)
                return rename(from, to) == 0 ? 0 : errno;
        /* An initially absent name never authorizes a replacement. */
#ifdef __APPLE__
        return renamex_np(from, to, RENAME_EXCL) == 0 ? 0 : errno;
#elif defined(__linux__) && defined(SYS_renameat2) && defined(RENAME_NOREPLACE)
        return syscall(SYS_renameat2, AT_FDCWD, from, AT_FDCWD, to,
                       RENAME_NOREPLACE) == 0 ? 0 : errno;
#else
        return ENOTSUP;
#endif
#endif
}

enum target_type {
        target_invalid, target_missing, target_regular, target_directory, target_other
};
enum plan_result { plan_invalid, plan_missing, plan_regular, plan_unknown };

#ifdef _WIN32
typedef wchar_t path_char;
typedef BY_HANDLE_FILE_INFORMATION file_id;
#define path_length wcslen
#define path_equal(a, b) (wcscmp(a, b) == 0)
#define current_directory L"."

static int separator(path_char c)
{
        return c == L'/' || c == L'\\';
}

static const path_char *system_path(const char *path)
{
        int units = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, path, -1, NULL, 0);
        if (units <= 0 || units > windows_path_capacity)
                error("Invalid Windows path: %s", path);
        path_char *wide = (path_char *) R_alloc(units, sizeof(*wide));
        if (!MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, path, -1, wide, units))
                error("Invalid Windows path: %s", path);
        return wide;
}

static enum target_type target_type(const path_char *path)
{
        DWORD attributes = GetFileAttributesW(path);
        if (attributes == INVALID_FILE_ATTRIBUTES) {
                DWORD reason = GetLastError();
                return reason == ERROR_FILE_NOT_FOUND || reason == ERROR_PATH_NOT_FOUND ?
                        target_missing : target_invalid;
        }
        if (attributes & (FILE_ATTRIBUTE_REPARSE_POINT | FILE_ATTRIBUTE_DEVICE))
                return target_other;
        return attributes & FILE_ATTRIBUTE_DIRECTORY ? target_directory : target_regular;
}

static HANDLE path_handle(const path_char *path)
{
        return CreateFileW(path, 0, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                           NULL, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, NULL);
}

static enum target_type parent_type(const path_char *path)
{
        enum target_type type = target_type(path);
        if (type != target_other)
                return type;
        HANDLE handle = path_handle(path);
        if (handle == INVALID_HANDLE_VALUE)
                return target_invalid;
        BY_HANDLE_FILE_INFORMATION info;
        int directory = GetFileInformationByHandle(handle, &info) &&
                (info.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY);
        CloseHandle(handle);
        return directory ? target_directory : target_invalid;
}

static int path_id(const path_char *path, file_id *id)
{
        HANDLE handle = path_handle(path);
        if (handle == INVALID_HANDLE_VALUE)
                return 0;
        int ok = GetFileInformationByHandle(handle, id);
        CloseHandle(handle);
        return ok;
}

static int same_id(file_id a, file_id b)
{
        return a.dwVolumeSerialNumber == b.dwVolumeSerialNumber &&
                a.nFileIndexHigh == b.nFileIndexHigh && a.nFileIndexLow == b.nFileIndexLow;
}

static int case_sensitive(const path_char *parent)
{
        HANDLE handle = path_handle(parent);
        if (handle == INVALID_HANDLE_VALUE)
                return -1;
        /* FileCaseSensitiveInfo (Windows 10), with its stable DWORD layout.
           Accept an indeterminate result on filesystems without this query. */
        DWORD flags = 0;
        int ok = GetFileInformationByHandleEx(handle, (FILE_INFO_BY_HANDLE_CLASS) 23,
                                             &flags, sizeof(flags));
        CloseHandle(handle);
        return ok ? (flags & 1) != 0 : -1;
}

static int possible_case_alias(const path_char *a, const path_char *b)
{
        return CompareStringOrdinal(a, -1, b, -1, TRUE) == CSTR_EQUAL;
}

static int component_valid(const path_char *start, size_t length)
{
        if (!length || start[length - 1] == L'.' || start[length - 1] == L' ')
                return 0;
        size_t stem = 0;
        while (stem < length && start[stem] != L'.')
                stem++;
        while (stem && start[stem - 1] == L' ')
                stem--;
        if (stem == 3 &&
            (CompareStringOrdinal(start, 3, L"CON", 3, TRUE) == CSTR_EQUAL ||
             CompareStringOrdinal(start, 3, L"PRN", 3, TRUE) == CSTR_EQUAL ||
             CompareStringOrdinal(start, 3, L"AUX", 3, TRUE) == CSTR_EQUAL ||
             CompareStringOrdinal(start, 3, L"NUL", 3, TRUE) == CSTR_EQUAL))
                return 0;
        if (stem == 4 && (wcschr(L"123456789¹²³", start[3]) != NULL) &&
            (CompareStringOrdinal(start, 3, L"COM", 3, TRUE) == CSTR_EQUAL ||
             CompareStringOrdinal(start, 3, L"LPT", 3, TRUE) == CSTR_EQUAL))
                return 0;
        for (size_t i = 0; i < length; i++)
                if (start[i] < 32 || wcschr(L"<>:\"|?*", start[i]))
                        return 0;
        return 1;
}

static int path_limits(const path_char *ancestor, size_t *component, size_t *remaining)
{
        HANDLE handle = path_handle(ancestor);
        if (handle == INVALID_HANDLE_VALUE)
                return 0;
        DWORD limit = 0;
        int ok = GetVolumeInformationByHandleW(handle, NULL, 0, NULL, &limit, NULL, NULL, 0);
        CloseHandle(handle);
        /* The complete spelling was already checked by the conversion and
           GetFileAttributesW, which applies the process's Win32 path rules. */
        *remaining = windows_path_capacity - 1;
        *component = limit;
        return ok && limit > 0;
}

#else
typedef char path_char;
typedef struct stat file_id;
#define path_length strlen
#define path_equal(a, b) (strcmp(a, b) == 0)
#define current_directory "."

static int separator(path_char c) { return c == '/'; }

static const char *system_path(const char *path) { return path; }

static enum target_type target_type(const path_char *path)
{
        struct stat info;
        if (lstat(path, &info) != 0)
                return errno == ENOENT ? target_missing : target_invalid;
        if (S_ISREG(info.st_mode))
                return target_regular;
        return S_ISDIR(info.st_mode) ? target_directory : target_other;
}

static enum target_type parent_type(const path_char *path)
{
        struct stat info;
        if (stat(path, &info) == 0)
                return S_ISDIR(info.st_mode) ? target_directory : target_invalid;
        if (errno != ENOENT)
                return target_invalid;
        return lstat(path, &info) == 0 || errno != ENOENT ? target_invalid : target_missing;
}

static int path_id(const path_char *path, file_id *id)
{
        return stat(path, id) == 0;
}

static int same_id(file_id a, file_id b)
{
        return a.st_dev == b.st_dev && a.st_ino == b.st_ino;
}

static int case_sensitive(const path_char *parent)
{
#if defined(__APPLE__)
        struct attrlist attributes = {0};
        struct {
                uint32_t length;
                vol_capabilities_attr_t volume;
        } result;
        attributes.bitmapcount = ATTR_BIT_MAP_COUNT;
        attributes.volattr = ATTR_VOL_INFO | ATTR_VOL_CAPABILITIES;
        if (getattrlist(parent, &attributes, &result, sizeof(result), 0) == 0 &&
            (result.volume.valid[VOL_CAPABILITIES_FORMAT] & VOL_CAP_FMT_CASE_SENSITIVE))
                return (result.volume.capabilities[VOL_CAPABILITIES_FORMAT] &
                        VOL_CAP_FMT_CASE_SENSITIVE) != 0;
#elif defined(__linux__)
        struct statfs fs;
        if (statfs(parent, &fs) != 0)
                return -1;
#ifdef FS_CASEFOLD_FL
        if (fs.f_type == EXT4_SUPER_MAGIC || fs.f_type == F2FS_SUPER_MAGIC ||
            fs.f_type == TMPFS_MAGIC) {
                int fd = open(parent, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
                if (fd < 0)
                        return -1;
                int flags = 0;
                int ok = ioctl(fd, FS_IOC_GETFLAGS, &flags);
                close(fd);
                if (ok == 0)
                        return (flags & FS_CASEFOLD_FL) == 0;
        }
#endif
#else
        (void) parent;
#endif
        return -1;
}

static wint_t fold_case(wchar_t c)
{
        /* ASCII filenames use the filesystem's case rules, not LC_CTYPE. */
        return c >= L'A' && c <= L'Z' ? (wint_t) (c + (L'a' - L'A')) : towlower(c);
}

static int possible_case_alias(const path_char *a, const path_char *b)
{
        mbstate_t state_a = {0}, state_b = {0};
        size_t left_a = strlen(a), left_b = strlen(b);
        while (left_a && left_b) {
                wchar_t ca, cb;
                size_t used_a = mbrtowc(&ca, a, left_a, &state_a);
                size_t used_b = mbrtowc(&cb, b, left_b, &state_b);
                if (used_a > left_a || used_b > left_b || !used_a || !used_b)
                        return 0;
                if (fold_case(ca) != fold_case(cb))
                        return 0;
                a += used_a;
                b += used_b;
                left_a -= used_a;
                left_b -= used_b;
        }
        return !left_a && !left_b;
}

static int component_valid(const path_char *start, size_t length)
{
        return length && !(length == 1 && start[0] == '.') &&
                !(length == 2 && start[0] == '.' && start[1] == '.');
}

static int path_limits(const path_char *ancestor, size_t *component, size_t *remaining)
{
        long name_max = pathconf(ancestor, _PC_NAME_MAX);
        long path_max = pathconf(ancestor, _PC_PATH_MAX);
        if (name_max <= 0 || path_max <= 0)
                return 0;
        *component = (size_t) name_max;
        *remaining = (size_t) path_max - 1; /* NUL included by the OS limit. */
        return 1;
}
#endif

static const path_char *path_leaf(const path_char *path)
{
        const path_char *leaf = path;
        for (const path_char *p = path; *p; p++)
                if (separator(*p))
                        leaf = p + 1;
        return leaf;
}

static path_char *path_prefix(const path_char *path, size_t length)
{
        path_char *prefix = (path_char *) R_alloc(length + 1, sizeof(*prefix));
        memcpy(prefix, path, length * sizeof(*prefix));
        prefix[length] = 0;
        return prefix;
}

static size_t parent_length(const path_char *path, size_t offset)
{
        /* Remove the final separator unless it is part of the root. */
        while (offset > 1 && separator(path[offset - 1])) {
#ifdef _WIN32
                if (offset == 3 && path[1] == L':')
                        break;
#endif
                if (offset == 2 && separator(path[0]))
                        break;
                offset--;
        }
        return offset;
}

static const path_char *path_parent(const path_char *path, const path_char *leaf)
{
        if (leaf == path)
                return current_directory;
        return path_prefix(path, parent_length(path, (size_t) (leaf - path)));
}

static enum plan_result planned_missing(const path_char *path, const path_char *leaf,
                                        const path_char **resolved_parent,
                                        const path_char **remaining_path);

int lea_path_target(const char *name, int allow_existing)
{
        const path_char *path = system_path(name);
        const path_char *leaf = path_leaf(path);
        if (!component_valid(leaf, path_length(leaf)))
                return 0;
        enum target_type type = target_type(path);
        if (type == target_regular)
                return allow_existing;
        if (type != target_missing)
                return 0;
        return parent_type(path_parent(path, leaf)) == target_directory &&
                planned_missing(path, leaf, NULL, NULL) == plan_missing;
}

typedef struct {
        const path_char *tail;
        const path_char *parent;
        file_id id;
        int exists;
} path_identity;

static path_identity identify(const char *name, const path_char *path,
                              const path_char *parent, const path_char *tail, int exists)
{
        path_identity identity = {tail, parent, {0}, exists};
        if (!path_id(exists ? path : parent, &identity.id))
                error("Cannot resolve filename identity: %s", name);
        return identity;
}

#ifdef __APPLE__
static int has_non_ascii(const char *s)
{
        for (; *s; s++)
                if ((unsigned char) *s >= 128)
                        return 1;
        return 0;
}

/* Compare canonical spellings only where the volume supports that equivalence.
   Core Foundation comparisons never replace the spelling passed to fopen. */
static int canonical_alias(const char *a, const char *b, const char *parent)
{
        CFStringRef first = CFStringCreateWithCString(NULL, a, kCFStringEncodingUTF8);
        CFStringRef second = CFStringCreateWithCString(NULL, b, kCFStringEncodingUTF8);
        int canonical = 0, folded = 0;
        if (first && second) {
                canonical = CFStringCompare(first, second, kCFCompareNonliteral) == kCFCompareEqualTo;
                folded = CFStringCompare(first, second, kCFCompareNonliteral |
                                         kCFCompareCaseInsensitive) == kCFCompareEqualTo;
        }
        int valid = first && second;
        if (first)
                CFRelease(first);
        if (second)
                CFRelease(second);
        if (!valid)
                return -1;
        if (!canonical && !folded)
                return 0;
        struct statfs fs;
        if (statfs(parent, &fs) != 0 || strcmp(fs.f_fstypename, "apfs") != 0)
                return -1;
        if (canonical)
                return 1;
        int sensitive = case_sensitive(parent);
        return sensitive < 0 ? -1 : !sensitive;
}
#endif

static void check_identity(path_identity first, path_identity second, const char *message)
{
        if (first.exists != second.exists || !same_id(first.id, second.id))
                return;
        if (first.exists || path_equal(first.tail, second.tail))
                error("%s", message);

        int alias = 0;
        if (possible_case_alias(first.tail, second.tail)) {
                int sensitive = case_sensitive(first.parent);
                alias = sensitive < 0 ? -1 : !sensitive;
#ifdef __APPLE__
        } else if (has_non_ascii(first.tail) || has_non_ascii(second.tail)) {
                alias = canonical_alias(first.tail, second.tail, first.parent);
#endif
        }
        if (alias < 0)
                error("Cannot determine filename equivalence for planned paths.");
        if (alias)
                error("%s", message);
}

void lea_distinct_paths(const char *const *paths, size_t count, const char *message)
{
        path_identity *ids = (path_identity *) R_alloc(count, sizeof(*ids));
        for (size_t i = 0; i < count; i++) {
                if (!*paths[i])
                        continue;
                const path_char *path = system_path(paths[i]);
                const path_char *leaf = path_leaf(path);
                int exists = target_type(path) != target_missing;
                ids[i] = identify(paths[i], path, path_parent(path, leaf), leaf, exists);
                for (size_t j = 0; j < i; j++)
                        if (*paths[j])
                                check_identity(ids[i], ids[j], message);
        }
}

static enum plan_result planned_missing(const path_char *path, const path_char *leaf,
                                        const path_char **resolved_parent,
                                        const path_char **remaining_path)
{
        /* Walk back to the nearest existing parent. Preserve the OS's
           resolution of existing components, including links and '..'. */
        path_char *parent = path_prefix(path, path_length(path));
        size_t offset = (size_t) (leaf - path);
        const path_char *ancestor = current_directory;
        while (offset) {
                parent[parent_length(path, offset)] = 0;
                enum target_type type = parent_type(parent);
                if (type == target_directory) {
                        ancestor = parent;
                        break;
                }
                if (type != target_missing)
                        return plan_invalid;
                while (offset && separator(path[offset - 1]))
                        offset--;
                while (offset && !separator(path[offset - 1]))
                        offset--;
        }
        size_t component, remaining;
        if (!path_limits(ancestor, &component, &remaining))
                return plan_unknown;
        if (path_length(path + offset) > remaining)
                return plan_invalid;
        for (const path_char *p = path + offset; *p;) {
                const path_char *end = p;
                while (*end && !separator(*end))
                        end++;
                size_t length = (size_t) (end - p);
                if (length > component || !component_valid(p, length))
                        return plan_invalid;
                while (separator(*end))
                        end++;
                p = end;
        }
        if (resolved_parent)
                *resolved_parent = ancestor;
        if (remaining_path)
                *remaining_path = path + offset;
        return plan_missing;
}

static enum plan_result planned_path(const path_char *path, const path_char **parent,
                                     const path_char **tail)
{
        const path_char *leaf = path_leaf(path);
        if (!component_valid(leaf, path_length(leaf)))
                return plan_invalid;
        enum target_type type = target_type(path);
        if (type == target_regular)
                return plan_regular;
        return type == target_missing ? planned_missing(path, leaf, parent, tail) : plan_invalid;
}

SEXP lea_validate_planned_paths(SEXP paths)
{
        if (TYPEOF(paths) != STRSXP || XLENGTH(paths) == 0)
                error("Planned paths must be a non-empty character vector.");
        SEXP present = PROTECT(allocVector(LGLSXP, XLENGTH(paths)));
        path_identity *ids = (path_identity *) R_alloc(XLENGTH(paths), sizeof(*ids));
        for (R_xlen_t i = 0; i < XLENGTH(paths); i++) {
                SEXP value = STRING_ELT(paths, i);
                if (value == NA_STRING || LENGTH(value) == 0 ||
                    getCharCE(value) == CE_BYTES || strlen(CHAR(value)) != (size_t) LENGTH(value))
                        error("Planned paths must contain non-empty filenames in a supported encoding.");
#ifdef _WIN32
                const char *path = translateCharUTF8(value);
#else
                const char *path = translateChar(value);
                SEXP native = PROTECT(mkCharCE(path, CE_NATIVE));
                if (strcmp(translateCharUTF8(value), translateCharUTF8(native)) != 0)
                        error("Planned path cannot be represented in the native encoding.");
                UNPROTECT(1);
#endif
                const path_char *system = system_path(path);
                const path_char *parent = NULL, *tail = NULL;
                enum plan_result result = planned_path(system, &parent, &tail);
                if (result == plan_invalid)
                        error("Invalid planned output path: %s", path);
                if (result == plan_unknown)
                        error("Cannot determine filesystem limits for planned output path: %s", path);
                LOGICAL(present)[i] = result == plan_regular;
                if (XLENGTH(paths) > 1) {
                        ids[i] = identify(path, system, parent, tail, result == plan_regular);
                        for (R_xlen_t j = 0; j < i; j++)
                                check_identity(ids[i], ids[j], "Planned filenames must be distinct.");
                }
        }
        UNPROTECT(1);
        return present;
}

/* Project publication keeps its ordered moves and recovery in R. This
   interface supplies only checked identities, access policy and exclusive
   moves. Its caller owns the staging directory and excludes concurrent
   modification of the selected project and its parents. */
static const char *project_string(SEXP value)
{
        if (TYPEOF(value) != STRSXP || XLENGTH(value) != 1 ||
            STRING_ELT(value, 0) == NA_STRING ||
            getCharCE(STRING_ELT(value, 0)) == CE_BYTES ||
            strlen(CHAR(STRING_ELT(value, 0))) != (size_t)LENGTH(STRING_ELT(value, 0)))
                error("Invalid project path argument.");
#ifdef _WIN32
        return translateCharUTF8(STRING_ELT(value, 0));
#else
        return translateChar(STRING_ELT(value, 0));
#endif
}

static file_id project_identity(const char *name)
{
        const path_char *path = system_path(name);
        enum target_type type = target_type(path);
        const path_char *leaf = path_leaf(path);
        file_id id;
        if (!component_valid(leaf, path_length(leaf)) ||
            (type != target_regular && type != target_directory) ||
            !path_id(path, &id))
                error("Invalid or unidentifiable project member: %s", name);
        return id;
}

static void project_token(file_id id, char *token, size_t capacity)
{
#ifdef _WIN32
        snprintf(token, capacity, "%lu:%lu:%lu",
                 (unsigned long)id.dwVolumeSerialNumber,
                 (unsigned long)id.nFileIndexHigh, (unsigned long)id.nFileIndexLow);
#else
        snprintf(token, capacity, "%ju:%ju", (uintmax_t)id.st_dev, (uintmax_t)id.st_ino);
#endif
}

#if defined(__APPLE__) || defined(__linux__)
static int project_access_fd(const char *name, struct stat *info, int *fd)
{
        struct stat before;
        *fd = -1;
        if (lstat(name, &before) != 0)
                return errno;
        int directory = S_ISDIR(before.st_mode);
        if (!directory && !S_ISREG(before.st_mode))
                return EACCES;
        *fd = open(name, O_RDONLY | O_NONBLOCK | O_NOFOLLOW | O_CLOEXEC);
        if (*fd < 0)
                return errno;
        int code = ordinary_access_type(*fd, info, directory);
        if (!code && (!same_id(before, *info) || info->st_uid != geteuid() ||
                      (!directory && info->st_nlink != 1)))
                code = EACCES;
        return code;
}

static int project_close(int fd, int code)
{
        if (fd >= 0 && close(fd) != 0 && !code)
                return errno;
        return code;
}

/* The prepared member has been written in an exclusively acquired private
   directory. Match the old access policy before exposing it under its name. */
static int project_access(const char *old, const char *prepared, int adjust, int writable)
{
        struct stat prior, next;
        int oldfd = -1, newfd = -1;
        int code = project_access_fd(old, &prior, &oldfd);
        if (!code && writable && !(prior.st_mode & S_IWUSR))
                code = EACCES;
        if (!code && prepared) {
                code = project_access_fd(prepared, &next, &newfd);
                if (!code && (prior.st_dev != next.st_dev ||
                              prior.st_uid != next.st_uid ||
                              prior.st_gid != next.st_gid ||
                              S_ISDIR(prior.st_mode) != S_ISDIR(next.st_mode)))
                        code = EACCES;
                if (!code && adjust && fchmod(newfd, prior.st_mode & 0777) != 0)
                        code = errno;
                if (!code)
                        code = ordinary_access_type(newfd, &next, S_ISDIR(prior.st_mode));
                if (!code && prior.st_mode != next.st_mode)
                        code = EACCES;
        }
        code = project_close(newfd, code);
        return project_close(oldfd, code);
}
#endif

#ifdef _WIN32
/* Read the Windows access policy without changing it. Compare the complete
   queried self-relative descriptor, so an indeterminate or differing policy
   remains a refusal. Advanced policy information must be queryable too. */
static PSECURITY_DESCRIPTOR project_security(const char *name, DWORD *size)
{
        const wchar_t *path = system_path(name);
#if defined(LABEL_SECURITY_INFORMATION) && defined(ATTRIBUTE_SECURITY_INFORMATION) && defined(SCOPE_SECURITY_INFORMATION)
        SECURITY_INFORMATION flags = OWNER_SECURITY_INFORMATION |
                GROUP_SECURITY_INFORMATION | DACL_SECURITY_INFORMATION |
                LABEL_SECURITY_INFORMATION | ATTRIBUTE_SECURITY_INFORMATION |
                SCOPE_SECURITY_INFORMATION;
#else
        error("Project access protection requires the Windows security policy APIs.");
        SECURITY_INFORMATION flags = 0;
#endif
        *size = 0;
        if (GetFileSecurityW(path, flags, NULL, 0, size) ||
            GetLastError() != ERROR_INSUFFICIENT_BUFFER || !*size)
                error("Cannot inspect project security: %s", name);
        DWORD capacity = *size;
        PSECURITY_DESCRIPTOR descriptor = R_alloc(capacity, 1);
        memset(descriptor, 0, capacity);
        if (!GetFileSecurityW(path, flags, descriptor, capacity, size) ||
            !IsValidSecurityDescriptor(descriptor) || *size > capacity)
                error("Cannot inspect project security: %s", name);
        return descriptor;
}

static int project_windows_access(const char *name, const char *prepared, int private, int writable)
{
        file_id id = project_identity(name);
        if (!(id.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) &&
            (id.nNumberOfLinks != 1 || (writable && (id.dwFileAttributes & FILE_ATTRIBUTE_READONLY))))
                return EACCES;
        DWORD requested = id.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY ?
                FILE_LIST_DIRECTORY | FILE_TRAVERSE : FILE_READ_DATA;
        if (writable)
                requested |= id.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY ?
                        FILE_ADD_FILE | FILE_ADD_SUBDIRECTORY : FILE_WRITE_DATA;
        HANDLE handle = CreateFileW(system_path(name), requested,
                                    FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                                    NULL, OPEN_EXISTING,
                                    FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT, NULL);
        if (handle == INVALID_HANDLE_VALUE)
                return EACCES;
        file_id inspected;
        int valid = GetFileInformationByHandle(handle, &inspected) &&
                same_id(id, inspected) && !(inspected.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT);
        if (!CloseHandle(handle) || !valid)
                return EACCES;
        DWORD size, next_size;
        PSECURITY_DESCRIPTOR descriptor = project_security(name, &size);
        PSID owner;
        BOOL defaulted, present;
        PACL dacl;
        if (!GetSecurityDescriptorOwner(descriptor, &owner, &defaulted) || !owner ||
            !GetSecurityDescriptorDacl(descriptor, &present, &dacl, &defaulted) ||
            !present || !dacl)
                return EACCES;
        HANDLE token;
        union {
                TOKEN_USER user;
                BYTE bytes[sizeof(TOKEN_USER) + SECURITY_MAX_SID_SIZE];
        } current;
        DWORD received;
        if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &token))
                return EACCES;
        BOOL owned = GetTokenInformation(token, TokenUser, &current, sizeof(current), &received)
                && EqualSid(owner, current.user.User.Sid);
        if (!CloseHandle(token) || !owned)
                return EACCES;
        if (private) {
                /* A private directory may be accessible to its owner and
                   trusted operating-system administrators only. */
                if (!(id.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY))
                        return EACCES;
                for (DWORD i = 0; i < dacl->AceCount; ++i) {
                        void *entry;
                        if (!GetAce(dacl, i, &entry))
                                return EACCES;
                        ACE_HEADER *header = entry;
                        if (header->AceType == ACCESS_DENIED_ACE_TYPE)
                                continue;
                        if (header->AceType != ACCESS_ALLOWED_ACE_TYPE)
                                return EACCES;
                        PSID sid = &((ACCESS_ALLOWED_ACE *)entry)->SidStart;
                        if (!EqualSid(owner, sid) &&
                            !IsWellKnownSid(sid, WinLocalSystemSid) &&
                            !IsWellKnownSid(sid, WinBuiltinAdministratorsSid))
                                return EACCES;
                }
        }
        if (prepared) {
                file_id next = project_identity(prepared);
                if (id.dwVolumeSerialNumber != next.dwVolumeSerialNumber ||
                    ((id.dwFileAttributes ^ next.dwFileAttributes) &
                     (FILE_ATTRIBUTE_DIRECTORY | FILE_ATTRIBUTE_READONLY | FILE_ATTRIBUTE_ENCRYPTED)) ||
                    (!(next.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) && next.nNumberOfLinks != 1))
                        return EACCES;
                PSECURITY_DESCRIPTOR other = project_security(prepared, &next_size);
                if (size != next_size || memcmp(descriptor, other, size))
                        return EACCES;
        }
        return 0;
}
#endif

SEXP lea_project_path(SEXP operation, SEXP source, SEXP destination, SEXP expected)
{
        const char *op = project_string(operation);
        const char *from = project_string(source);
        file_id id = project_identity(from);
        char token[128];
        project_token(id, token, sizeof(token));
        if (!strcmp(op, "identity"))
                return mkString(token);

        if (!strcmp(op, "check") || !strcmp(op, "protect") ||
            !strcmp(op, "match") || !strcmp(op, "private") || !strcmp(op, "policy")) {
                int code = EACCES;
                const char *to = (!strcmp(op, "protect") || !strcmp(op, "match")) ?
                        project_string(destination) : NULL;
#if defined(__APPLE__) || defined(__linux__)
                code = project_access(from, to, !strcmp(op, "protect"), strcmp(op, "policy") != 0);
                if (!code && !strcmp(op, "private") &&
                    (!S_ISDIR(id.st_mode) || (id.st_mode & 077)))
                        code = EACCES;
#elif defined(_WIN32)
                code = project_windows_access(from, to, !strcmp(op, "private"), strcmp(op, "policy") != 0);
#else
                (void)to;
#endif
                if (code)
                        error("Cannot establish project access protection: %s (status %d)", from, code);
                return mkString(token);
        }
        if (strcmp(token, project_string(expected)))
                error("Project member identity has changed: %s", from);
        if (!strcmp(op, "rmdir")) {
                int code = EACCES;
                if (target_type(system_path(from)) != target_directory)
                        error("Invalid project directory for removal: %s", from);
#if defined(__APPLE__) || defined(__linux__)
                code = project_access(from, NULL, 0, 1);
                if (!code && !same_id(id, project_identity(from)))
                        code = EACCES;
                if (!code && rmdir(from) != 0)
                        code = errno;
#elif defined(_WIN32)
                code = project_windows_access(from, NULL, 0, 1);
                if (!code && !same_id(id, project_identity(from)))
                        code = EACCES;
                if (!code && !RemoveDirectoryW(system_path(from)))
                        code = (int)GetLastError();
#endif
                if (code)
                        error("Cannot remove empty project directory: %s (status %d)", from, code);
                return R_NilValue;
        }
        if (strcmp(op, "move"))
                error("Unknown project publication operation.");
        const char *to = project_string(destination);
        const path_char *target = system_path(to);
        const path_char *leaf = path_leaf(target);
        const path_char *parent = path_parent(target, leaf);
        file_id parent_id;
        size_t component, remaining;
        if (!component_valid(leaf, path_length(leaf)) ||
            target_type(target) != target_missing ||
            target_type(parent) != target_directory ||
            !path_id(parent, &parent_id) ||
            !path_limits(parent, &component, &remaining) ||
            path_length(leaf) > component || path_length(leaf) > remaining)
                error("Invalid or occupied project publication destination: %s", to);
#ifdef _WIN32
        if (id.dwVolumeSerialNumber != parent_id.dwVolumeSerialNumber)
#else
        if (id.st_dev != parent_id.st_dev)
#endif
                error("Project publication requires the same volume: %s", to);
        /* No R allocation or interrupt check after a successful move. */
        int code = lea_publish_output(from, to, 0);
        if (code)
                error("Cannot move project member: %s to %s (status %d)", from, to, code);
        return R_NilValue;
}
