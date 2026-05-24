import numpy as np
from numba import cuda, types as numba_types
import math


@cuda.jit
def parallel_lu_decomposition_gpu(A, count, n, sign_flag, batch_start=0):
    # Параллельное LU-разложение на GPU
    batch_idx_in_block = cuda.blockIdx.x
    batch_idx_global = batch_start + batch_idx_in_block
    i, j = cuda.threadIdx.x, cuda.threadIdx.y

    if batch_idx_global >= count:
        return
    if i >= n or j >= n:
        return

    shared_A = cuda.shared.array((32, 33), numba_types.float32)
    shared_A[i, j] = A[batch_idx_global, i, j]
    cuda.syncthreads()

    for k in range(n - 1):
        # поиск ведущего элемента
        max_row = k
        if i == k and j == k and shared_A[k, k] == 0:
            for row in range(k + 1, n):
                if shared_A[row, k] != 0:
                    max_row = row

        cuda.syncthreads()

        # перестановка строк
        if j < n and i == k and max_row != k:
            # Перестановка строк k и max_row
            shared_A[k, j], shared_A[max_row, j] = shared_A[max_row, j], shared_A[k, j]
            cuda.atomic.add(sign_flag, batch_idx_global, 1)

        cuda.syncthreads()

        # вычисление множителей
        if i > k and i < n and j == k:      # <--- Тут беда с оптимизацией
            if shared_A[k, k] != 0:
                shared_A[i, k] = shared_A[i, k] / shared_A[k, k]

        cuda.syncthreads()

        # обновление матрицы
        if i > k and i < n and j > k and j < n:
            shared_A[i, j] = shared_A[i, j] - shared_A[i, k] * shared_A[k, j]

        cuda.syncthreads()

    A[batch_idx_global, i, j] = shared_A[i, j]


@cuda.jit
def parallel_compute_determinant_gpu(A, count, n, det_data, sign_flag, batch_start=0):
    # Параллельное вычисление определителя
    batch_idx_in_block = cuda.blockIdx.x
    batch_idx_global = batch_start + batch_idx_in_block
    tid = cuda.threadIdx.x

    if batch_idx_global >= count or tid >= n:
        return

    # Каждый поток добавляет логарифм своего диагонального элемента
    diag_val = A[batch_idx_global, tid, tid]
    if diag_val != 0:
        log_val = math.log(abs(diag_val))
    else:
        log_val = -math.inf
    cuda.atomic.add(det_data, batch_idx_global, log_val)

    if diag_val < 0:
        cuda.atomic.add(sign_flag, batch_idx_global, 1)

    cuda.syncthreads()

    if tid == 0:
        total_log = det_data[batch_idx_global]
        total_sign = sign_flag[batch_idx_global]

        sign = 1 if (total_sign % 2) == 0 else -1
        det_data[batch_idx_global] = sign * math.exp(total_log)


def determinant_gpu(matrices, max_blocks_per_launch=128):
    count = matrices.shape[0]
    n = matrices[0].shape[0] if count != 0 else 0

    # Копируем матрицу на устройство
    d_matrices = cuda.to_device(matrices.astype(np.float32))
    det_data_init = np.zeros(count, dtype=np.float32)
    sign_flag_init = np.zeros(count, dtype=np.int32)
    d_det_data = cuda.to_device(det_data_init)
    d_sign_data = cuda.to_device(sign_flag_init)

    # Настраиваем grid и block для параллельного выполнения
    threads_per_block_lu = (n, n)
    threads_per_block_det = n

    for start_idx in range(0, count, max_blocks_per_launch):
        end_idx = min(start_idx + max_blocks_per_launch, count)
        blocks_per_grid = end_idx - start_idx

        # LU-разложение для текущего батча
        parallel_lu_decomposition_gpu[blocks_per_grid, threads_per_block_lu](
            d_matrices, count, n, d_sign_data, start_idx
        )

        # Вычисление определителя для текущего батча
        parallel_compute_determinant_gpu[blocks_per_grid, threads_per_block_det](
            d_matrices, count, n, d_det_data, d_sign_data, start_idx
        )

    # Возвращаем все определители
    return d_det_data.copy_to_host()


count = 2
n = 3
matrices = np.random.rand(count, n, n).astype(np.float32)

det_gpu = determinant_gpu(matrices)

det_numpy = []
for i in range(count):
    det_numpy.append(np.linalg.det(matrices[i]))

print(f"\nGPU определители: {det_gpu}")
print(f"NumPy определители: {det_numpy}")
print(f"\nМатрица 16x16 - Разница:")
for i in range(count): print(f" {abs(det_gpu[i] - det_numpy[i])}")


%timeit determinant_gpu(matrices)

%timeit for i in range(count): np.linalg.det(matrices[i])
