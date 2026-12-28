ps_read_template <- function(path) {
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("Install the 'readxl' package to read the data template.", call. = FALSE)
  }
  rd <- function(s) {
    d <- as.data.frame(suppressMessages(readxl::read_excel(path, sheet = s, skip = 3,
                                                           guess_max = 5000)))
    d <- d[!is.na(d[[1]]) & d[[1]] != "", , drop = FALSE]
    names(d) <- sub(" .*", "", names(d))
    d
  }
  st <- rd("Siswa"); tk <- rd("Tugas"); ni <- rd("Nilai_Individu"); nk <- rd("Nilai_Kelompok")
  if (!nrow(ni) || !nrow(nk)) stop("The template contains no individual or group scores.", call. = FALSE)
  scores <- function(d, prefix, n) {
    z <- as.data.frame(lapply(setNames(paste0(prefix, seq_len(n)), paste0(prefix, seq_len(n))),
                              function(v) suppressWarnings(as.numeric(d[[v]]))))
    z[, colSums(!is.na(z)) > 0, drop = FALSE]
  }
  chk <- function(x, ref, what) {
    bad <- setdiff(x, ref)
    if (length(bad)) stop("Unknown ", what, ": ", paste(bad, collapse = ", "), call. = FALSE)
  }
  chk(ni$kode_siswa, st$kode_siswa, "kode_siswa")
  chk(c(ni$kode_tugas, nk$kode_tugas), tk$kode_tugas, "kode_tugas")
  k <- match(ni$kode_tugas, tk$kode_tugas)
  project <- tk$jenis[k] == "Proyek kelompok"
  if (anyNA(project)) stop("Fill in 'jenis' for every task in sheet Tugas.", call. = FALSE)
  no <- suppressWarnings(as.integer(tk$proyek_ke[k]))
  if (any(project & is.na(no))) stop("Fill in 'proyek_ke' for every group project.", call. = FALSE)
  s <- match(ni$kode_siswa, st$kode_siswa)
  gr <- as.matrix(st[paste0("kelompok_proyek_", 1:3)])
  group <- rep(NA_character_, nrow(ni))
  group[project] <- gr[cbind(s[project], no[project])]
  if (anyNA(group[project])) {
    stop("No group in sheet Siswa for: ",
         paste(utils::head(unique(ni$kode_siswa[project & is.na(group)]), 5), collapse = ", "), call. = FALSE)
  }
  I <- scores(ni, "K", 6); P <- scores(nk, "P", 5)
  list(ind = cbind(data.frame(person = ni$kode_siswa, school = st$sekolah[s], group = group,
                              task = ni$kode_tugas, rater = ni$kode_penilai), I),
       prod = cbind(data.frame(group = nk$kode_kelompok, task = nk$kode_tugas,
                               rater = nk$kode_penilai), P),
       ind_criteria = names(I), prod_criteria = names(P))
}
