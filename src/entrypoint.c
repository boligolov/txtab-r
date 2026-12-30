// Hands the registration of routines over to Rust, so that the linker keeps the static library.
void R_init_txtab_extendr(void *dll);
void register_extendr_panic_hook(void);

void R_init_txtab(void *dll) {
    register_extendr_panic_hook();
    R_init_txtab_extendr(dll);
}
