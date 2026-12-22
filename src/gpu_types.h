// The GPU solve's configuration, request rows, subject state and buffers.
// Body of gpu_solve.cpp, #included once there.
#ifndef RXODE2_GPU_TYPES_H
#define RXODE2_GPU_TYPES_H

// The request rows and host state the model's host library
// (rxode2gpu/rxg_host.h) takes, in its order: the parameters, and the
// arguments from a request q and host state st.
#define RXG_HOST_PARAMS                                                     \
  double *y, double *rd, int *ri, double *p0, double *p1, double *pl,       \
    double *ir, int *on, double *ad, int *ai, double *hs, double *hrec,     \
    double *od, int *oi
#define RXG_HOST_ARGS(q, st)                                                \
  (q).y.data(), (q).rd.data(), (q).ri.data(), (q).p0.data(), (q).p1.data(), \
    (q).pl.data(), (q).ir.data(), (q).on.data(), (st).ad.data(),            \
    (st).ai.data(), (st).hs.data(), (st).hrec.data(),                       \
    rxGpuSolveCfg.od.data(), rxGpuSolveCfg.oi.data()

// rxg_host_round() of the model's host library
typedef void (*rxGpuHostRound_t)(int *n, int *nthreads, RXG_HOST_PARAMS);

// rxg_host_timeline() of the model's host library: n subjects' timelines
typedef void (*rxGpuHostTimeline_t)(int *n, int *nthreads, int *off, RXG_HOST_PARAMS);

// The request layout of rxode2gpu/rxg_round.h
#define RXGS_RD_T0 0
#define RXGS_RD_T1 1
#define RXGS_RD_H 2
#define RXGS_RD_SHIFT 3
#define RXGS_RD_TPK 4
#define RXGS_RD_LAMBDA 5
#define RXGS_RD_YJ 6
#define RXGS_RD_HI 7
#define RXGS_RD_LOW 8
#define RXGS_RD_TOLF 9
#define RXGS_RI_SUB 0
#define RXGS_RI_COV 1
#define RXGS_RI_NONMEM 2
#define RXGS_RI_INIT 3
#define RXGS_RI_ISTATE 4
#define RXGS_INIT_ALL 3
#define RXGS_INIT_HIST 2 // RXG_INIT_HIST

typedef struct rxGpuSolveCfg_t {
  int on;                  // a GPU solve is set up
  int armed;               // installed by R for the next solve setup
  std::string key;         // the model it is for (model_vars name)
  int gen;                 // bumped by every install: workspaces re-allocate
  int threads;             // OpenMP team of the host work
  int slots;               // thread slots the solve setup sized its pools for
  rxGpuHostRound_t round;  // host build of the round
  rxGpuHostTimeline_t timeline; // host build of the timelines (NULL: rounds only)
  rxGpuCl *cl;             // OpenCL run (NULL: CPU backend)
  int dims[RXG_D_N];       // layout (dims[RXG_D_NSUB] = slots)
  std::vector<double> od;
  std::vector<int> oi;
} rxGpuSolveCfg_t;

static rxGpuSolveCfg_t rxGpuSolveCfg = {0, 0, std::string(), 0, 1, 0, NULL, NULL, NULL, {0}, {}, {}};

// error texts of the device return codes (postSolve() indexes -istate-1)
static const char *rxGpuErr[] = {
  "the device integrator reached mxstep",
  "the device integrator step size fell below its minimum",
  "the device integrator is not available for this model",
  "stiffness detected",
  "the delay() history of the device integrator is full"
};

// Per-subject (or per-slot) integrator state for the host build
struct rxGpuHostState {
  std::vector<double> ad, hs, hrec;
  std::vector<int> ai;
  void alloc(int n) {
    const int *d = rxGpuSolveCfg.dims;
    rxMemAssign(gpuHostState, ad, (size_t)n*d[RXG_D_AD], 0.0);
    rxMemAssign(gpuHostState, ai, (size_t)n*d[RXG_D_AI], 0);
    rxMemAssign(gpuHostState, hs, (size_t)n*d[RXG_D_HHDR], 0.0);
    rxMemAssign(gpuHostState, hrec, d[RXG_D_DELAY] ? (size_t)n*d[RXG_D_HCAP]*d[RXG_D_HREC] : 1, 0.0);
  }
};

// Request buffers of n rows
struct rxGpuReq {
  std::vector<double> y, rd, p0, p1, pl, ir;
  std::vector<int> ri, on;
  void alloc(int n) {
    const int *d = rxGpuSolveCfg.dims;
    rxMemAssign(gpuHostWork, y, (size_t)n*d[RXG_D_NEQ1], 0.0);
    rxMemAssign(gpuHostWork, rd, (size_t)n*d[RXG_D_RD], 0.0);
    rxMemAssign(gpuHostWork, ri, (size_t)n*d[RXG_D_RI], 0);
    rxMemAssign(gpuHostWork, p0, (size_t)n*d[RXG_D_NPAR1], 0.0);
    rxMemAssign(gpuHostWork, p1, (size_t)n*d[RXG_D_NPAR1], 0.0);
    rxMemAssign(gpuHostWork, pl, (size_t)n*d[RXG_D_NLHS1], 0.0);
    rxMemAssign(gpuHostWork, ir, (size_t)n*d[RXG_D_NEQ1], 0.0);
    rxMemAssign(gpuHostWork, on, (size_t)n*d[RXG_D_NEQ1], 1);
  }
  // the timeline rows of a launch (counted as gpuTimeline)
  void allocTimeline(int n) {
    const int *d = rxGpuSolveCfg.dims;
    rxMemAssign(gpuTimeline, y, (size_t)n*d[RXG_D_NEQ1], 0.0);
    rxMemAssign(gpuTimeline, rd, (size_t)n*d[RXG_D_RD], 0.0);
    rxMemAssign(gpuTimeline, ri, (size_t)n*d[RXG_D_RI], 0);
    rxMemAssign(gpuTimeline, p0, (size_t)n*d[RXG_D_NPAR1], 0.0);
    rxMemAssign(gpuTimeline, p1, (size_t)n*d[RXG_D_NPAR1], 0.0);
    rxMemAssign(gpuTimeline, pl, (size_t)n*d[RXG_D_NLHS1], 0.0);
    rxMemAssign(gpuTimeline, ir, (size_t)n*d[RXG_D_NEQ1], 0.0);
    rxMemAssign(gpuTimeline, on, (size_t)n*d[RXG_D_NEQ1], 1);
  }
};

typedef struct rxGpuSub {
  int id;        // subject id
  int st;        // RXGS_*
  int i;         // record
  int istate;    // 1 restart, 2 continuing (device RXG_SUCCESS), < 0 failed
  int bad;
  int init;      // the next request starts the integrator state
  int req;       // posted a request (y from xp to t1)
  int row;       // row of the last round holding its result; -1 none
  double xp, xout, t1, h;
  double *yp;
  int neq[2];
} rxGpuSub;

// Buffers reused across solves: allocated for the installed layout
// (rxGpuSolveCfg.gen) and grown, never shrunk, with the number of rows.  A
// subject's first request carries the init bits, so state a reused slot holds
// from an earlier subject is never read.
struct rxGpuWork {
  int gen = -1;
  int n = 0;
  rxGpuReq q, q2;       // one request per slot, and the round's packed rows
  rxGpuReq qt;          // timeline rows (RXG_D_NROW of them)
  rxGpuHostState st;    // AutoSwitch and delay() state per slot (host round)
  std::vector<rxGpuSub> sub;
  std::vector<int> active, map, off;
  int nt = 0;
  void ensure(int rows, bool host, bool batch) {
    if (rows < 1) rows = 1;
    int trow = batch ? rxGpuSolveCfg.dims[RXG_D_NROW] : 0;
    if (gen == rxGpuSolveCfg.gen && rows <= n && trow <= nt &&
        (!host || !st.ad.empty())) return;
    q.alloc(rows);
    if (batch) {
      q2.alloc(rows);
      rxMemAssign(gpuHostWork, sub, (size_t)rows, rxGpuSub());
      rxMemAssign(gpuHostWork, active, (size_t)rows, 0);
      rxMemAssign(gpuHostWork, map, (size_t)rows, 0);
    }
    if (trow > 0) {
      qt.allocTimeline(trow);
      rxMemAssign(gpuTimeline, off, (size_t)rows + 1, 0);
    }
    if (host) st.alloc(rows);
    gen = rxGpuSolveCfg.gen;
    n = rows;
    nt = trow;
  }
  void release() {
    q = rxGpuReq();
    q2 = rxGpuReq();
    qt = rxGpuReq();
    std::vector<int>().swap(off);
    nt = 0;
    st = rxGpuHostState();
    std::vector<rxGpuSub>().swap(sub);
    std::vector<int>().swap(active);
    std::vector<int>().swap(map);
    gen = -1;
    n = 0;
  }
};

#endif // RXODE2_GPU_TYPES_H
