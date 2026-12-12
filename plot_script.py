import os, re, io, glob
from datetime import datetime
from concurrent.futures import ProcessPoolExecutor, as_completed

import numpy as np
import matplotlib
matplotlib.use("Agg")
from matplotlib.figure import Figure
from matplotlib.backends.backend_agg import FigureCanvasAgg

_num_re = re.compile(r'(?<![eE])(\d*\.\d+|\d+)([+-])(\d+)')

def load_output_data(file_path):
    with open(file_path, 'r') as f:
        lines = f.readlines()
    if len(lines) < 5:
        return None
    body = ''.join(lines[4:])
    body = _num_re.sub(r'\1e\2\3', body)
    try:
        data = np.loadtxt(io.StringIO(body))
        return np.atleast_2d(data)
    except Exception:
        return None


def make_all_plots(data, base_name, out_path):
    r       = data[:, 0] * 100
    n_e     = data[:, 1]
    n_i     = data[:, 2]
    phi     = data[:, 3]
    r_half  = data[:, 4][1:] * 100
    E_r     = data[:, 5][1:]
    j_e     = data[:, 6][1:]
    j_i     = data[:, 7][1:]
    j_tot   = data[:, 8][1:]

    fig = Figure(figsize=(15, 10), dpi=100)
    axs = fig.subplots(2, 2)

    # 1. Концентрации
    ax = axs[0, 0]
    ax.plot(r, n_e, 'b-', lw=1.3, label='n_e')
    ax.plot(r, n_i, 'r-', lw=1.3, label='n_i')
    ax.set_xlabel('r, м'); ax.set_ylabel('Концентрация, м⁻³')
    ax.set_title('n_e(r), n_i(r)'); ax.legend(); ax.grid(alpha=0.3, ls='--')

    # 2. Потенциал
    ax = axs[0, 1]
    ax.plot(r, phi, 'g-', lw=1.3)
    ax.set_xlabel('r, м'); ax.set_ylabel('φ, В')
    ax.set_title('φ(r)'); ax.grid(alpha=0.3, ls='--')

    # 3. Поле
    ax = axs[1, 0]
    ax.plot(r_half, E_r, 'm-', lw=1.3)
    ax.axhline(0, color='r', alpha=0.3, lw=0.5)
    ax.set_xlabel('r, м'); ax.set_ylabel('E_r, В/м')
    ax.set_title('E_r(r)'); ax.grid(alpha=0.3, ls='--')

    # 4. Токи частиц
    ax = axs[1, 1]
    ax.plot(r_half, j_e, 'b-', lw=1.3, label='j_e')
    ax.plot(r_half, j_i, 'r-', lw=1.3, label='j_i')
    j_mean = float(np.mean(j_tot))
    ax.plot(r_half, j_tot, 'g-', lw=2.0, label='j_tot')
    ax.axhline(j_mean, color='k', ls=':', lw=1.2,
               label=f'<j> = {j_mean:.3e} А/м²')
    ax.axhline(0, color='r', alpha=0.3, lw=0.5)
    ax.set_xlabel('r, м'); ax.set_ylabel('j, А/м²')
    ax.set_title('Полный ток и токи частиц'); ax.legend(); ax.grid(alpha=0.3, ls='--')

    fig.suptitle(base_name, fontsize=11)
    fig.subplots_adjust(hspace=0.45, wspace=0.28, top=0.93)
    fig.savefig(out_path, dpi=100)


def process_file(args):
    file_path, out_folder = args
    data = load_output_data(file_path)
    if data is None:
        return None
    base = os.path.splitext(os.path.basename(file_path))[0]
    out_path = os.path.join(out_folder, f'{base}_all.png')
    make_all_plots(data, base, out_path)
    return out_path


if __name__ == '__main__':
    files = sorted(glob.glob('output_*.txt'))
    if not files:
        print('Нет output_*.txt')
        raise SystemExit(1)

    out_folder = f"plots_{datetime.now():%Y%m%d_%H%M%S}"
    os.makedirs(out_folder, exist_ok=True)

    max_workers = min(8, os.cpu_count() or 1)
    with ProcessPoolExecutor(max_workers=max_workers) as ex:
        futures = [ex.submit(process_file, (f, out_folder)) for f in files]
        for fut in as_completed(futures):
            res = fut.result()
            if res:
                print('saved', res)

    print('Готово:', out_folder)
