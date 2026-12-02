#ifdef _WIN32
enum { WINDOWS_LC_CTYPE = 2 };

char *setlocale(int category, char const *locale);

__attribute__((constructor)) static void read_file_names_as_utf8(void) {
    setlocale(WINDOWS_LC_CTYPE, ".UTF-8");
}
#endif
