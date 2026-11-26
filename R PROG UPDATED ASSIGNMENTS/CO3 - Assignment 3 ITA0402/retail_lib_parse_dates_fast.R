parse_dates_multi <-
function (x) 
{
    u <- unique(x)
    d <- parse_dates_slow(u)
    d[match(x, u)]
}
