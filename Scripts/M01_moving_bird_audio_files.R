frog_aru <- dir_ls("/media/will/Timbermill/Bird_Anuran_ARUs")
all_aru_files <- dir_ls(frog_aru) 
all_aru_info <- file_info(all_aru_files) |> 
  select(path, size) |> 
  mutate(date = ymd(str_extract(basename(path), "\\d{8}")))

glimpse(all_aru_info)

all_bird_files <- all_aru_info |> 
  filter(size > fs_bytes("20M") & date >= ymd("20260501")) |> 
  mutate(plot.path = paste0("/media/will/Timbermill/Bird_ARUs/", basename(dirname(path))),
         file.name = basename(path))
  
glimpse(all_bird_files)

new_aru_paths <- unique(all_bird_files$plot.path)
dir_create(new_aru_paths)


file_copy(
  path = all_bird_files$path,
  new_path = path(all_bird_files$plot.path,  all_bird_files$file.name)
)
