#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Локальный скрипт для построения графиков из output_*.txt файлов
Использование: python plot_script.py
"""

import matplotlib.pyplot as plt
import numpy as np
import glob
import os
import re
from datetime import datetime

# ============================================================================
# ФУНКЦИИ ОБРАБОТКИ ДАННЫХ
# ============================================================================

def fix_number_format(s):
    """Исправляет числа вида '1.352515-217' на '1.352515e-217'"""
    if isinstance(s, (int, float)):
        return float(s)
    
    s = str(s).strip()
    pattern = r'([+-]?\d*\.?\d+)([+-])(\d+)'
    match = re.search(pattern, s)
    
    if match:
        base = match.group(1)
        sign = match.group(2)
        exp = match.group(3)
        corrected = f"{base}e{sign}{exp}"
        try:
            return float(corrected)
        except:
            return 0.0
    
    try:
        return float(s)
    except:
        return 0.0


def load_output_data(file_path):
    """
    Читает output файл, возвращает словарь с данными
    Формат: r_k n_e n_i potential r_k_half E_r j_e j_i j_tot
    """
    data = {}
    try:
        with open(file_path, 'r') as f:
            lines = f.readlines()
        
        # Пропускаем первые 4 строки (заголовок)
        data_lines = lines[4:]
        
        # Списки для данных
        r_k_list = []
        n_e_list = []
        n_i_list = []
        potential_list = []
        r_k_half_list = []
        E_r_list = []
        j_e_list = []
        j_i_list = []
        j_tot_list = []
        
        for line in data_lines:
            if not line.strip():
                continue
            
            parts = line.strip().split()
            if len(parts) < 8:
                continue
            
            try:
                r_k_list.append(fix_number_format(parts[0]))
                n_e_list.append(fix_number_format(parts[1]))
                n_i_list.append(fix_number_format(parts[2]))
                potential_list.append(fix_number_format(parts[3]))
                r_k_half_list.append(fix_number_format(parts[4]))
                E_r_list.append(fix_number_format(parts[5]))
                j_e_list.append(fix_number_format(parts[6]))
                j_i_list.append(fix_number_format(parts[7]))
                j_tot_list.append(fix_number_format(parts[8]))
            except:
                continue
        
        if len(r_k_list) == 0:
            return None
        
        # Сохраняем данные как numpy массивы
        data['r_k'] = np.array(r_k_list)
        data['n_e'] = np.array(n_e_list)
        data['n_i'] = np.array(n_i_list)
        data['potential'] = np.array(potential_list)
        data['r_k_half'] = np.array(r_k_half_list)
        data['E_r'] = np.array(E_r_list)
        data['j_e'] = np.array(j_e_list)
        data['j_i'] = np.array(j_i_list)
        data['j_tot'] = np.array(j_tot_list)
        
        return data
        
    except:
        return None


# ============================================================================
# ОСНОВНАЯ ФУНКЦИЯ ПОСТРОЕНИЯ
# ============================================================================

def plot_all(file_paths, output_folder='plots'):
    """
    Основная функция: строит все графики для списка файлов
    """
    # Создаём папку для графиков
    os.makedirs(output_folder, exist_ok=True)
    
    # Подпапки для разных типов графиков
    subfolders = {
        'n_e': os.path.join(output_folder, 'n_e'),
        'n_i': os.path.join(output_folder, 'n_i'),
        'n_both': os.path.join(output_folder, 'n_both'),
        'potential': os.path.join(output_folder, 'potential'),
        'E_r': os.path.join(output_folder, 'E_r'),
        'j_e': os.path.join(output_folder, 'j_e'),
        'j_i': os.path.join(output_folder, 'j_i'),
        'j_tot': os.path.join(output_folder, 'j_tot'),
    }
    
    for folder in subfolders.values():
        os.makedirs(folder, exist_ok=True)
    
    # Обрабатываем каждый файл
    for file_path in file_paths:
        data = load_output_data(file_path)
        if data is None:
            continue
        
        # Базовое имя файла без расширения
        base_name = os.path.basename(file_path).replace('.txt', '')
        
        # ---- 1. n_e (электроны) ----
        plt.figure(figsize=(12, 6))
        plt.plot(data['r_k'], data['n_e'], 'b-', linewidth=1.5)
        plt.xlabel('r, м')
        plt.ylabel('n_e, м⁻³')
        plt.title(f'n_e(r) - {base_name}')
        plt.grid(True, alpha=0.3, linestyle='--')
        plt.tight_layout()
        plt.savefig(os.path.join(subfolders['n_e'], f'{base_name}_n_e.png'), dpi=150)
        plt.close()
        
        # ---- 2. n_i (ионы) ----
        plt.figure(figsize=(12, 6))
        plt.plot(data['r_k'], data['n_i'], 'r-', linewidth=1.5)
        plt.xlabel('r, м')
        plt.ylabel('n_i, м⁻³')
        plt.title(f'n_i(r) - {base_name}')
        plt.grid(True, alpha=0.3, linestyle='--')
        plt.tight_layout()
        plt.savefig(os.path.join(subfolders['n_i'], f'{base_name}_n_i.png'), dpi=150)
        plt.close()
        
        # ---- 3. n_e и n_i на одном графике ----
        plt.figure(figsize=(12, 6))
        plt.plot(data['r_k'], data['n_e'], 'b-', linewidth=1.5, label='n_e')
        plt.plot(data['r_k'], data['n_i'], 'r-', linewidth=1.5, label='n_i')
        plt.xlabel('r, м')
        plt.ylabel('Концентрация, м⁻³')
        plt.title(f'n_e(r) и n_i(r) - {base_name}')
        plt.legend(loc='best')
        plt.grid(True, alpha=0.3, linestyle='--')
        plt.tight_layout()
        plt.savefig(os.path.join(subfolders['n_both'], f'{base_name}_n_both.png'), dpi=150)
        plt.close()
        
        # ---- 4. Потенциал ----
        plt.figure(figsize=(12, 6))
        plt.plot(data['r_k'], data['potential'], 'g-', linewidth=1.5)
        plt.xlabel('r, м')
        plt.ylabel('φ, В')
        plt.title(f'φ(r) - {base_name}')
        plt.grid(True, alpha=0.3, linestyle='--')
        plt.tight_layout()
        plt.savefig(os.path.join(subfolders['potential'], f'{base_name}_potential.png'), dpi=150)
        plt.close()
        
        # ---- 5. E_r (без первых точек - нулевых) ----
        # Убираем первые элементы, где стоят нули
        r_half_clean = data['r_k_half'][1:]
        E_r_clean = data['E_r'][1:]
        
        plt.figure(figsize=(12, 6))
        plt.plot(r_half_clean, E_r_clean, 'm-', linewidth=1.5)
        plt.xlabel('r, м')
        plt.ylabel('E_r, В/м')
        plt.title(f'E_r(r) - {base_name}')
        plt.grid(True, alpha=0.3, linestyle='--')
        plt.axhline(y=0, color='r', alpha=0.3, linewidth=0.5)
        plt.tight_layout()
        plt.savefig(os.path.join(subfolders['E_r'], f'{base_name}_E_r.png'), dpi=150)
        plt.close()
        
        # ---- 6. j_e (без первых точек) ----
        j_e_clean = data['j_e'][1:]
        
        plt.figure(figsize=(12, 6))
        plt.plot(r_half_clean, j_e_clean, 'b-', linewidth=1.5)
        plt.xlabel('r, м')
        plt.ylabel('j_e, А/м²')
        plt.title(f'j_e(r) - {base_name}')
        plt.grid(True, alpha=0.3, linestyle='--')
        plt.axhline(y=0, color='r', alpha=0.3, linewidth=0.5)
        plt.tight_layout()
        plt.savefig(os.path.join(subfolders['j_e'], f'{base_name}_j_e.png'), dpi=150)
        plt.close()
        
        # ---- 7. j_i (без первых точек) ----
        j_i_clean = data['j_i'][1:]
        
        plt.figure(figsize=(12, 6))
        plt.plot(r_half_clean, j_i_clean, 'r-', linewidth=1.5)
        plt.xlabel('r, м')
        plt.ylabel('j_i, А/м²')
        plt.title(f'j_i(r) - {base_name}')
        plt.grid(True, alpha=0.3, linestyle='--')
        plt.axhline(y=0, color='r', alpha=0.3, linewidth=0.5)
        plt.tight_layout()
        plt.savefig(os.path.join(subfolders['j_i'], f'{base_name}_j_i.png'), dpi=150)
        plt.close()
        
        # ---- 8. j_e, j_i и суммарный ток j_tot ----
        j_total = data['j_tot'][1:]  # Суммируем без первых точек
        
        plt.figure(figsize=(12, 6))
        plt.plot(r_half_clean, j_e_clean, 'b-', linewidth=1.5, label='j_e')
        plt.plot(r_half_clean, j_i_clean, 'r-', linewidth=1.5, label='j_i')
        plt.plot(r_half_clean, j_total, 'g-', linewidth=2.5, label='j_tot')

        # Вычисляем среднее значение суммарного тока
        j_mean = np.mean(j_total)

        # Добавляем горизонтальную линию среднего значения
        plt.axhline(y=j_mean, color='k', linestyle=':', linewidth=1.5, alpha=0.7, 
            label=f'<j> = {j_mean:.3e} А/м²')

        plt.xlabel('r, м')
        plt.ylabel('Плотность тока, А/м²')
        plt.title(f'j_e(r), j_i(r) и суммарный ток - {base_name}')
        plt.legend(loc='best')
        plt.grid(True, alpha=0.3, linestyle='--')
        plt.axhline(y=0, color='r', alpha=0.3, linewidth=0.5)
        plt.tight_layout()
        plt.savefig(os.path.join(subfolders['j_tot'], f'{base_name}_j_tot.png'), dpi=150)
        plt.close()


# ============================================================================
# ЗАПУСК СКРИПТА
# ============================================================================

if __name__ == '__main__':
    # Поиск всех output файлов
    file_paths = glob.glob('output_*.txt')
    
    if not file_paths:
        print("Ошибка: файлы output_*.txt не найдены!")
        exit(1)
    
    # Создаём папку с результатами (с меткой времени)
    timestamp = datetime.now().strftime("%Y%m%d_%H%M%S")
    output_folder = f'plots_{timestamp}'
    
    # Строим графики
    plot_all(file_paths, output_folder)
    
    print(f"Графики сохранены в папку: {output_folder}/")
