static int n = 0;
int ctr_next(int unused) { (void)unused; return ++n; }
int ctr_get(int unused) { (void)unused; return n; }
