################################################################################
# DOWNLOAD NODE DATA
#
################################################################################

library(renv)
renv::install('cellular-tracking-technologies/celltracktech')
library(celltracktech)
#library(dotenv)
library(duckplyr)

################################################################################

#system('touch .env; echo "your token here" >> .env')

# load the env file
#load_dot_env(file='.env')

# get your api key from the env file
my_token <- "your token here"

myproject <- "Canada Motus" # CTT project

outpath <- "./processed-data/" # where your downloaded files are to go

# Create project name folder
create_outpath(paste0(outpath, myproject, '/'))


# Connect to Database using DuckDB -----------------------------------------------------
con <- DBI::dbConnect(duckdb::duckdb(), 
                      dbdir = "./sql-databases/iona-nodes.duckdb", 
                      read_only = FALSE)

get_my_data(my_token = my_token,
            outpath = outpath, 
            db_name = con,
            myproject = myproject,
            mystation = "V30B0154C531",
            begin = as.Date("2025-11-18"),
            end = as.Date("2026-11-26"),
            filetypes=c("raw", "node_health", "gps"))

update_db(con, outpath, myproject)

# load raw data table and find unique tags
unique_tags = tbl(con, 'raw') |> 
  group_by(tag_id) |>
  summarize(num_detect = n()) |>
  select(tag_id, num_detect) |>
  arrange(desc(num_detect)) |>
  collect()

# list tables in database
DBI::dbListTables(con)

