project_root <- rprojroot::find_root(rprojroot::has_file("DESCRIPTION"), path = getwd())
source(file.path(project_root, "scripts", "load_functions.R"))
load_abs_functions(project_root)
