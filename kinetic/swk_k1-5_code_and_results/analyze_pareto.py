#!/usr/bin/env python3
"""Pareto / accuracy-vs-cost analysis for SWK results.

Reads the JSON results in ./results and produces all useful figures:
  - fig_pareto.png          : error vs DOF envelopes (T=5/T=10, space-time/final-time)
  - fig_pareto_wall.png     : wall-clock cost to reach accuracy targets
  - fig_study_convergence.png: convergence of E/f/p2/W errors vs DOF (study_T*.json)
  - fig_study_t5_t10.png    : T=5 vs T=10 error growth (study_T*.json)
  - fig_aniso.png           : anisotropic cell aspect-ratio study
  - fig_aniso_heatmap.png   : error heatmap over (Nq, Npc) per k
Also writes pareto_table.json/txt and pareto_wall.txt as before.

All paths are relative to this script's directory (or the workspace root).
"""
import json, glob, os, math
import numpy as np
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt

ROOT = os.path.dirname(os.path.abspath(__file__))
RES = os.path.join(ROOT, 'results')
os.makedirs(RES, exist_ok=True)

# palette (validated reference palette slots)
COL = {1: '#257de0', 2: '#f47230', 3: '#00b894', 4: '#f2a600', 5: '#6a4ce2'}
MK = {1: 'o', 2: 'v', 3: 's', 4: 'D', 5: '^'}
LS = {1: '-', 2: '--', 3: '-', 4: '-.', 5: '-'}
PLACECOL = {'centroid': '#257de0', 'offset': '#f47230'}


def load_json(path):
    with open(path) as f:
        return json.load(f)


def savefig(fig, name):
    path = os.path.join(RES, name)
    fig.savefig(path, dpi=200, bbox_inches='tight')
    plt.close(fig)
    print(f"wrote {path}")


def front(pts):
    """Lower envelope (min error for increasing DOF)."""
    pts = sorted(pts)
    f, best = [], np.inf
    for dof, e in pts:
        if e < best:
            f.append((dof, e))
            best = e
    return f


def style_ax(ax):
    ax.grid(color='#e7e7e7', lw=0.8)
    ax.spines[['top', 'right']].set_visible(False)
    for s in ('left', 'bottom'):
        ax.spines[s].set_color('#c2c2c2')
    ax.tick_params(colors='#666666')


def load_pareto():
    R = {}
    for f in sorted(glob.glob(os.path.join(RES, 'pareto_k*.json'))):
        d = load_json(f)['results']
        if not d:
            continue
        k = d[0]['k']
        R[k] = [r for r in d if r.get('finite', True)]
    return R


def load_study(name):
    p = os.path.join(RES, name)
    if not os.path.exists(p):
        return None, []
    d = load_json(p)
    return d.get('T'), d.get('results', [])


# -------------------- pareto tables (as before) --------------------
def make_tables(R):
    ks = sorted(R)
    metrics = [('st5', 'E-field, space-time rel. L2, T=5'), ('T5', 'E-field, final-time rel. L2, T=5'),
               ('st10', 'E-field, space-time rel. L2, T=10'), ('T10', 'E-field, final-time rel. L2, T=10')]
    targets = [1e-2, 1e-3, 1e-4, 1e-5, 1e-6]
    out = {}
    lines = []
    for mk, mlabel in metrics:
        lines.append(f"\n{mlabel}: smallest tested DOF reaching the target (grid Nq x Npc)")
        lines.append("target   " + "".join(f"k={k:<22d}" for k in ks))
        for tg in targets:
            row = f"{tg:7.0e}  "
            for k in ks:
                c = [(r['dof'], r) for r in R[k] if r.get(mk, np.inf) <= tg]
                if c:
                    dof, r = min(c, key=lambda t: t[0])
                    row += f"{dof:>8d} ({r['Nq']}x{r['Npc']})".ljust(24)
                    out.setdefault(mk, {}).setdefault(str(tg), {})[str(k)] = dof
                else:
                    row += "-".ljust(24)
                    out.setdefault(mk, {}).setdefault(str(tg), {})[str(k)] = None
            lines.append(row)
    txt = "\n".join(lines)
    print(txt)
    with open(os.path.join(RES, 'pareto_table.json'), 'w') as f:
        json.dump(out, f, indent=1)
    with open(os.path.join(RES, 'pareto_table.txt'), 'w') as f:
        f.write(txt)

    # wall time table
    wlines = ["wall time [s] of the cheapest tested run reaching the target (T=10 space-time error); grid in brackets"]
    for tg in targets:
        row = f"{tg:7.0e}  "
        for k in ks:
            c = [r for r in R[k] if r.get('st10', np.inf) <= tg]
            if c:
                r = min(c, key=lambda r: r['wall'])
                row += f"{r['wall']:6.0f}s ({r['Nq']}x{r['Npc']}, {r['dof']//1000}k DOF)".ljust(30)
            else:
                row += "-".ljust(30)
        wlines.append(row)
    wtxt = "\n".join(wlines)
    print("\n" + wtxt)
    with open(os.path.join(RES, 'pareto_wall.txt'), 'w') as f:
        f.write(wtxt)


# -------------------- figure 1: pareto envelopes --------------------
def fig_pareto(R):
    ks = sorted(R)
    panels = [
        ('st5',  'T = 5, space-time E error'),
        ('T5',   'T = 5, final-time E error'),
        ('st10', 'T = 10, space-time E error'),
        ('T10',  'T = 10, final-time E error'),
    ]
    fig, axs = plt.subplots(2, 2, figsize=(12, 9), sharey=True)
    for ax, (mk, ttl) in zip(axs.flat, panels):
        for k in ks:
            pts = [(r['dof'], r[mk]) for r in R[k] if 0 < r.get(mk, np.inf) <= 1.0]
            if not pts:
                continue
            ax.scatter(*zip(*pts), s=14, color=COL.get(k, '#888'), alpha=0.25, marker=MK.get(k, 'o'), linewidths=0)
            fr = front(pts)
            if fr:
                ax.plot(*zip(*fr), color=COL.get(k, '#888'), lw=2, marker=MK.get(k, 'o'), ms=5, label=f"k={k}")
                ax.annotate(f"k={k}", fr[-1], textcoords='offset points', xytext=(5, -4), fontsize=8, color=COL.get(k, '#444'))
        ax.set_xscale('log'); ax.set_yscale('log'); ax.set_ylim(3e-8, 1.5)
        ax.set_title(ttl, fontsize=11, color='#191919')
        ax.set_xlabel('total degrees of freedom (numbers stored)')
        style_ax(ax)
    axs[0, 0].set_ylabel('relative E-field error vs spectral reference')
    axs[1, 0].set_ylabel('relative E-field error vs spectral reference')
    # single legend
    handles, labels = axs[0, 0].get_legend_handles_labels()
    fig.legend(handles, labels, loc='upper center', ncol=len(labels), frameon=False, fontsize=9, bbox_to_anchor=(0.5, 1.02))
    fig.suptitle('Accuracy vs DOF (lower envelope over all tested cell grids; faint points = every grid)', fontsize=11, color='#555', y=1.04)
    fig.tight_layout()
    savefig(fig, 'fig_pareto.png')


# -------------------- figure 2: wall time --------------------
def fig_pareto_wall(R):
    ks = sorted(R)
    targets = [1e-2, 1e-3, 1e-4, 1e-5, 1e-6]
    fig, axes = plt.subplots(1, 2, figsize=(12, 4.8))
    # (a) wall time of cheapest run reaching target (st10)
    ax = axes[0]
    width = 0.15
    x = np.arange(len(targets))
    for i, k in enumerate(ks):
        vals = []
        for tg in targets:
            c = [r for r in R[k] if r.get('st10', np.inf) <= tg]
            vals.append(min(r['wall'] for r in c) if c else np.nan)
        ax.bar(x + i * width, vals, width, label=f'k={k}', color=COL.get(k, '#888'))
    ax.set_xticks(x + width * (len(ks) - 1) / 2)
    ax.set_xticklabels([f'{tg:.0e}' for tg in targets])
    ax.set_yscale('log')
    ax.set_xlabel('target space-time E error (T=10)')
    ax.set_ylabel('wall time [s] (cheapest run meeting target)')
    ax.set_title('Wall-clock cost to reach accuracy', fontsize=11, color='#191919')
    ax.legend(frameon=False, fontsize=9)
    style_ax(ax)

    # (b) error vs wall time scatter + envelope
    ax = axes[1]
    for k in ks:
        pts = [(r['wall'], r['st10']) for r in R[k] if 0 < r.get('st10', np.inf) <= 1.0]
        if not pts:
            continue
        ax.scatter(*zip(*pts), s=18, color=COL.get(k, '#888'), alpha=0.3, marker=MK.get(k, 'o'), linewidths=0)
        # envelope in (wall, err): sort by wall, keep decreasing err
        pts_s = sorted(pts)
        env, best = [], np.inf
        for w, e in pts_s:
            if e < best:
                env.append((w, e)); best = e
        if env:
            ax.plot(*zip(*env), color=COL.get(k, '#888'), lw=1.8, marker=MK.get(k, 'o'), ms=5, label=f'k={k}')
    ax.set_xscale('log'); ax.set_yscale('log'); ax.set_ylim(3e-8, 1.5)
    ax.set_xlabel('wall time [s]')
    ax.set_ylabel('space-time E error (T=10)')
    ax.set_title('Error vs wall time (lower envelope)', fontsize=11, color='#191919')
    ax.legend(frameon=False, fontsize=9)
    style_ax(ax)
    fig.tight_layout()
    savefig(fig, 'fig_pareto_wall.png')


# -------------------- figure 3: study convergence (T10) --------------------
def fig_study_convergence():
    T, res = load_study('study_T10.json')
    if not res:
        print("no study_T10.json")
        return
    # focus on centroid for clean comparison (offset is a separate marker)
    panels = [
        ('errE_st', 'E-field space-time rel. L2'),
        ('errE_T',  'E-field final-time rel. L2'),
        ('errfT',   'distribution f error at T=10'),
        ('Werr',    'W (field energy) relative error'),
    ]
    # extract f error at T=10
    for r in res:
        errf = r.get('errf', {})
        # key may be '10.0' or '10'
        r['errfT'] = errf.get('10.0', errf.get('10', errf.get(str(int(T)) + '.0', np.nan)))
    fig, axs = plt.subplots(2, 2, figsize=(12, 9), sharey=False)
    for ax, (key, ttl) in zip(axs.flat, panels):
        for k in sorted(set(r['k'] for r in res)):
            for placement, mkr, alpha, lsuf in [('centroid', 'o', 1.0, ''), ('offset', 'x', 0.7, ' (offset)')]:
                pts = [(r['dof'], r[key]) for r in res
                       if r['k'] == k and r.get('placement') == placement and np.isfinite(r.get(key, np.nan)) and r.get(key, 0) > 0]
                if not pts:
                    continue
                pts = sorted(pts)
                label = f"k={k}{lsuf}" if (placement == 'centroid' or True) else None
                # only label centroid to avoid clutter
                lbl = f"k={k}" if placement == 'centroid' else (f"k={k} offset" if k in (2,3) else None)
                ax.plot([p[0] for p in pts], [p[1] for p in pts], marker=mkr, ms=5, lw=1.6,
                        color=COL.get(k, '#888'), alpha=alpha, linestyle='-' if placement == 'centroid' else '--',
                        label=lbl)
        ax.set_xscale('log'); ax.set_yscale('log')
        ax.set_xlabel('DOF (VARS_PER_PARTICLE * N)')
        ax.set_title(ttl, fontsize=11, color='#191919')
        style_ax(ax)
    # dedupe legend
    handles, labels = axs[0, 0].get_legend_handles_labels()
    seen = {}
    for h, l in zip(handles, labels):
        if l not in seen:
            seen[l] = h
    fig.legend(seen.values(), seen.keys(), loc='upper center', ncol=4, frameon=False, fontsize=8, bbox_to_anchor=(0.5, 1.02))
    fig.suptitle(f'Convergence vs DOF (study, T={int(T) if T else 10}, centroid=solid, offset=dashed)', fontsize=11, color='#555', y=1.04)
    fig.tight_layout()
    savefig(fig, 'fig_study_convergence.png')


# -------------------- figure 4: T=5 vs T=10 --------------------
def fig_study_t5_t10():
    _, r5 = load_study('study_T5.json')
    _, r10 = load_study('study_T10.json')
    if not r5 or not r10:
        print("missing study_T5/T10")
        return
    # index by (k, placement, Nq, Npc)
    def key(r):
        return (r['k'], r.get('placement', 'centroid'), r['Nq'], r['Npc'])
    m5 = {key(r): r for r in r5}
    m10 = {key(r): r for r in r10}
    common = [k for k in m10 if k in m5]
    if not common:
        print("no common study runs")
        return
    fig, axes = plt.subplots(1, 3, figsize=(14, 4.8))
    metrics = [('errE_st', 'space-time E error'), ('errE_T', 'final-time E error'), ('p2err', 'p^2 moment error')]
    for ax, (mk, ttl) in zip(axes, metrics):
        for k in sorted(set(c[0] for c in common)):
            for placement, marker, ls in [('centroid', 'o', '-'), ('offset', 'x', '--')]:
                pts = []
                for c in common:
                    if c[0] != k or c[1] != placement:
                        continue
                    a, b = m5[c], m10[c]
                    va, vb = a.get(mk), b.get(mk)
                    if va and vb and np.isfinite(va) and np.isfinite(vb) and va > 0 and vb > 0:
                        pts.append((va, vb, a['dof']))
                if not pts:
                    continue
                xs, ys, ds = zip(*pts)
                ax.scatter(xs, ys, s=28, color=COL.get(k, '#888'), marker=marker, alpha=0.7,
                           label=f"k={k} {placement}")
        # diagonal
        lims = [1e-7, 2.0]
        ax.plot(lims, lims, color='#bbbbbb', lw=1, ls='--', zorder=0)
        ax.set_xscale('log'); ax.set_yscale('log')
        ax.set_xlim(lims); ax.set_ylim(lims)
        ax.set_xlabel('T = 5')
        ax.set_ylabel('T = 10')
        ax.set_title(ttl, fontsize=11, color='#191919')
        ax.set_aspect('equal')
        style_ax(ax)
    handles, labels = axes[0].get_legend_handles_labels()
    # dedupe
    seen = {}
    for h, l in zip(handles, labels):
        seen.setdefault(l, h)
    fig.legend(seen.values(), seen.keys(), loc='upper center', ncol=4, frameon=False, fontsize=8, bbox_to_anchor=(0.5, 1.03))
    fig.suptitle('Error growth: T=5 vs T=10 (points above diagonal worsen by T=10)', fontsize=11, color='#555', y=1.05)
    fig.tight_layout()
    savefig(fig, 'fig_study_t5_t10.png')


# -------------------- figure 5: anisotropy --------------------
def fig_aniso():
    T, res = load_study('study_aniso_T10.json')
    if not res:
        print("no study_aniso_T10.json")
        return
    # compute aspect ratio Npc/Nq (larger = finer in p relative to q)
    for r in res:
        r['ratio'] = r['Npc'] / r['Nq']
        r['hq_over_hp'] = r['hq'] / r['hp']

    ks = sorted(set(r['k'] for r in res))
    fig, axes = plt.subplots(2, 2, figsize=(12, 9))

    # (a) error vs DOF, colored by ratio (per k separately) - show as lines per Nq
    for ax, k in zip(axes[0], ks):
        sub = [r for r in res if r['k'] == k]
        for Nq in sorted(set(r['Nq'] for r in sub)):
            pts = sorted([(r['dof'], r['errE_st'], r['Npc']) for r in sub if r['Nq'] == Nq])
            if not pts:
                continue
            xs, ys, npcs = zip(*pts)
            ax.plot(xs, ys, marker='o', ms=4, lw=1.2, label=f"Nq={Nq}")
            # annotate Npc
            for x, y, npc in pts:
                ax.annotate(str(npc), (x, y), textcoords='offset points', xytext=(3, 3), fontsize=6, color='#666')
        ax.set_xscale('log'); ax.set_yscale('log')
        ax.set_title(f'k={k}: space-time E error vs DOF (labels = Npc)', fontsize=10, color='#191919')
        ax.set_xlabel('DOF'); ax.set_ylabel('space-time E error (T=10)')
        ax.legend(frameon=False, fontsize=7, ncol=2)
        style_ax(ax)

    # (b) error vs aspect ratio hq/hp for each fixed Nq
    for ax, k in zip(axes[1], ks):
        sub = [r for r in res if r['k'] == k]
        for Nq in sorted(set(r['Nq'] for r in sub)):
            pts = sorted([(r['hq_over_hp'], r['errE_st']) for r in sub if r['Nq'] == Nq])
            if not pts:
                continue
            ax.plot([p[0] for p in pts], [p[1] for p in pts], marker='o', ms=4, lw=1.2, label=f"Nq={Nq}")
        ax.axvline(2.0, color='#bbbbbb', lw=1, ls='--')  # roughly isotropic in (q,p) units? depends
        ax.set_xscale('log'); ax.set_yscale('log')
        ax.set_title(f'k={k}: error vs cell aspect ratio hq/hp', fontsize=10, color='#191919')
        ax.set_xlabel('hq / hp (cell aspect ratio)')
        ax.set_ylabel('space-time E error (T=10)')
        ax.legend(frameon=False, fontsize=7, ncol=2)
        style_ax(ax)

    fig.suptitle(f'Anisotropic cell study (T={int(T) if T else 10}): does q/p cell aspect ratio bias k-comparison?', fontsize=11, color='#555')
    fig.tight_layout()
    savefig(fig, 'fig_aniso.png')


def fig_aniso_heatmap():
    T, res = load_study('study_aniso_T10.json')
    if not res:
        return
    ks = sorted(set(r['k'] for r in res))
    fig, axes = plt.subplots(1, len(ks), figsize=(5.5 * len(ks), 4.8), squeeze=False)
    for ax, k in zip(axes[0], ks):
        sub = [r for r in res if r['k'] == k]
        Nqs = sorted(set(r['Nq'] for r in sub))
        Npcs = sorted(set(r['Npc'] for r in sub))
        grid = np.full((len(Npcs), len(Nqs)), np.nan)
        for r in sub:
            i = Npcs.index(r['Npc'])
            j = Nqs.index(r['Nq'])
            grid[i, j] = r['errE_st']
        # log color
        g = np.ma.masked_invalid(grid)
        if g.count() == 0:
            continue
        vmin, vmax = np.nanmin(grid), np.nanmax(grid)
        im = ax.imshow(g, origin='lower', aspect='auto',
                       norm=matplotlib.colors.LogNorm(vmin=max(vmin, 1e-8), vmax=vmax),
                       cmap='viridis')
        ax.set_xticks(range(len(Nqs))); ax.set_xticklabels(Nqs)
        ax.set_yticks(range(len(Npcs))); ax.set_yticklabels(Npcs)
        ax.set_xlabel('Nq'); ax.set_ylabel('Npc')
        ax.set_title(f'k={k} space-time E error', fontsize=11, color='#191919')
        # annotate values
        for i in range(len(Npcs)):
            for j in range(len(Nqs)):
                v = grid[i, j]
                if np.isfinite(v):
                    ax.text(j, i, f'{v:.1e}', ha='center', va='center', fontsize=6, color='white')
        fig.colorbar(im, ax=ax, shrink=0.85)
    fig.suptitle(f'Anisotropy heatmap: error over (Nq, Npc) grid (T={int(T) if T else 10})', fontsize=11, color='#555')
    fig.tight_layout()
    savefig(fig, 'fig_aniso_heatmap.png')


def main():
    R = load_pareto()
    if not R:
        print("No pareto_k*.json files found in", RES)
    else:
        ks = sorted(R)
        print(f"loaded pareto data for k={ks}: " + ", ".join(f"k={k} ({len(R[k])} runs)" for k in ks))
        make_tables(R)
        fig_pareto(R)
        fig_pareto_wall(R)
    fig_study_convergence()
    fig_study_t5_t10()
    fig_aniso()
    fig_aniso_heatmap()
    print("done.")


if __name__ == '__main__':
    main()
