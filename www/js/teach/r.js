// Worked R lessons. Same cafe tables and same order as the Python lessons in py.js. Later steps can use names saved in earlier ones.
export const R = {
load1: { idea: 'select keeps the columns you name and drops the rest.', steps: [
  ['menu$item gives you one column by itself. It is a list of values, not a table.', 'menu$item'],
  ['select always gives back a table, even for one column. List the names without quotes.', 'menu |>\n  select(item, price)'],
  ['The columns come back in the order you list them.', 'menu |>\n  select(price, item)'] ],
  trap: ['Read |> as "then". The table goes in on the left, so do not name it again inside.', 'menu |>\n  select(menu, item)'] },
load2: { idea: 'Filtering happens in two moves: ask a yes or no question about every row, then keep the rows that said yes.', steps: [
  ['Ask the question. You get one TRUE or FALSE per row.', 'menu$price > 4'],
  ['filter asks it for you and keeps only the TRUE rows.', 'menu |>\n  filter(price > 4)'],
  ['A comma between questions means "and". For "or", use |. Use == to ask "is it equal".', 'menu |>\n  filter(price > 4, kind == "drink")'] ],
  trap: ['Text needs quotes. Without them, R looks for something named drink.', 'menu |>\n  filter(kind == drink)'] },
load3: { idea: 'Each step hands a new table to the next one. Read the pipe from top to bottom.', steps: [
  ['Sort by a column. Smallest comes first unless you say otherwise.', 'menu |>\n  arrange(price)'],
  ['Now take the top rows of that sorted table. Together they mean "the two cheapest".', 'menu |>\n  arrange(price) |>\n  head(2)'],
  ['desc flips the direction for the most expensive. Keep the columns you want at the end.', 'menu |>\n  arrange(desc(price)) |>\n  head(2) |>\n  select(item, price)'] ],
  trap: ['Order matters. If head comes first, you sort whichever two rows happened to be on top, and the bagel never gets a chance.', 'menu |>\n  head(2) |>\n  arrange(price)'] },
load4: { idea: 'count sorts rows into piles and measures each pile, all in one word.', steps: [
  ['Here is the long way. group_by makes the piles and n() counts the rows in each. "Latte" and "latte" are two different piles.', 'orders |>\n  group_by(item) |>\n  summarise(n = n())'],
  ['count does both. The new column is called n unless you name it.', 'orders |>\n  count(item)'],
  ['The result is an ordinary table, so you can keep going. Here is the most common item on top.', 'orders |>\n  count(item, name = "orders") |>\n  arrange(desc(orders))'] ],
  trap: ['On a finished count, counting again gives one row per item with a 1. Count the raw rows, not the summary.', 'orders |>\n  count(item) |>\n  count(item, name = "again")'] },
clean1: { idea: 'To fix text, clean the column inside mutate, which puts the fixed version back into the table.', steps: [
  ['str_trim removes spaces at both ends.', 'str_trim(guests$city)'],
  ['Wrap a second fix around it. Read it from the inside out: trim, then make it Durham. Its siblings are str_to_lower and str_to_upper.', 'str_to_title(str_trim(guests$city))'],
  ['So far the table has not changed. mutate gives you the table with that column replaced.', 'guests |>\n  mutate(city = str_to_title(str_trim(city)))'] ],
  trap: ['Use a new name on the left and you get an extra column, while the messy one stays.', 'guests |>\n  mutate(clean = str_to_title(str_trim(city)))'] },
clean2: { idea: 'A number stored as text looks fine until you do math with it. Convert it first and decide what happens to the bad values.', steps: [
  ['na_if swaps one known bad value for NA. Do that for the ones you expect.', 'na_if(menu$price, "ask")'],
  ['as.numeric converts the text. Anything it cannot read, such as the blank, becomes NA.', 'as.numeric(na_if(menu$price, "ask"))'],
  ['Put it back with mutate and math works. na.rm = TRUE means "skip the missing ones".', 'menu |>\n  mutate(price = as.numeric(na_if(price, "ask"))) |>\n  summarise(avg = mean(price, na.rm = TRUE))'] ],
  trap: ['Here is the problem you are fixing. R refuses to do math on text, even when it looks like a number.', 'menu$price * 2'] },
clean3: { idea: 'A repeat is a row that matches an earlier row in every column. Look at what is repeated before you remove it.', steps: [
  ['duplicated marks each row that has already appeared. The first copy is FALSE.', 'duplicated(orders)'],
  ['distinct removes those rows and keeps the first copy.', 'orders |>\n  distinct()'],
  ['Name a column to compare only that one. .keep_all = TRUE keeps the other columns. Ana loses her tea, so use it only when you mean it.', 'orders |>\n  distinct(guest, .keep_all = TRUE)'] ],
  trap: ['Only exact copies count. A stray space or capital makes two rows different, and both stay.', 'data.frame(item = c("tea", "tea ")) |>\n  distinct()'] },
clean4: { idea: 'A date stored as text is only characters. Turn it into a real date and R can sort it, compare it and take it apart.', steps: [
  ['The function name is the order of the parts. ymd reads year, month, day, and gives NA for the tea, which is written another way.', 'ymd(orders$day)'],
  ['mdy reads month, day, year. It gets the tea and misses the others.', 'mdy(orders$day)'],
  ['coalesce goes row by row and takes the first answer that is not missing. Together they cover every row, and sorting now works.', 'orders |>\n  mutate(day = coalesce(mdy(day), ymd(day))) |>\n  arrange(day)'] ],
  trap: ['If your file writes the day first, use dmy. The same text then means November 2.', 'dmy("02/11/2025")'] },
clean5: { idea: 'Big cleanups are easier one fix at a time. Add a line, run it, look, then add the next.', steps: [
  ['Drop the repeats first.', 'raw |>\n  distinct()'],
  ['Add the text fix.', 'raw |>\n  distinct() |>\n  mutate(item = str_to_lower(str_trim(item)))'],
  ['One mutate can fix several columns. Put each on its own line, separated by commas.', 'raw |>\n  distinct() |>\n  mutate(\n    item = str_to_lower(str_trim(item)),\n    price = as.numeric(na_if(price, "ask"))\n  )'] ],
  trap: ['Saving shows nothing. If your last line is df <- ..., there is no table to check, so end with df on its own line.', null] },
shape1: { idea: 'In a wide table, some of the data is hiding in the column names. pivot_longer moves those names into a column of their own.', steps: [
  ['Say which columns to stack, here everything from mon to tue. Each name goes into name and each number into value.', 'sales |>\n  pivot_longer(mon:tue)'],
  ['Give those two new columns real names.', 'sales |>\n  pivot_longer(\n    mon:tue,\n    names_to = "day",\n    values_to = "cups"\n  )'],
  ['Why bother? Now day is data, so you can group by it.', 'sales |>\n  pivot_longer(mon:tue, names_to = "day", values_to = "cups") |>\n  group_by(day) |>\n  summarise(cups = sum(cups))'] ],
  trap: ['The new names are text you are making up, so names_to and values_to need quotes.', 'sales |>\n  pivot_longer(mon:tue, names_to = day, values_to = cups)'] },
shape2: { idea: 'To go wide, you choose one column for the rows, one for the new column headings, and something to put in the cells.', steps: [
  ['Counting pairs gives a long table. South never sold a latte, so that pair is simply absent.', 'orders |>\n  count(shop, item)'],
  ['names_from picks the headings and values_from fills the cells. The absent pair becomes NA.', 'orders |>\n  count(shop, item) |>\n  pivot_wider(names_from = item, values_from = n)'],
  ['Here an absent pair really means zero, so say that.', 'orders |>\n  count(shop, item) |>\n  pivot_wider(\n    names_from = item,\n    values_from = n,\n    values_fill = 0\n  )'] ],
  trap: ['Any column you leave in takes part in making rows. An extra id column would give one row per id, so count or drop columns first.', null] },
shape3: { idea: 'case_when tries your tests from top to bottom and stops at the first one that is true.', steps: [
  ['Start with one test. Rows that match nothing get NA.', 'menu |>\n  mutate(level = case_when(\n    price < 3 ~ "low"\n  ))'],
  ['Add the next range. Tea is exactly 3, so it fails "under 3" and lands in mid. You do not need to repeat "3 or more", because lower prices are already taken.', 'menu |>\n  mutate(level = case_when(\n    price < 3 ~ "low",\n    price < 5 ~ "mid"\n  ))'],
  ['TRUE is always true, so on the last line it means "everything else".', 'menu |>\n  mutate(level = case_when(\n    price < 3 ~ "low",\n    price < 5 ~ "mid",\n    TRUE ~ "high"\n  ))'] ],
  trap: ['Put the wide test first and it grabs the cookie too, so "low" is never used.', 'menu |>\n  mutate(level = case_when(\n    price < 5 ~ "mid",\n    price < 3 ~ "low",\n    TRUE ~ "high"\n  ))'] },
group1: { idea: 'Split the rows into piles, squash each pile into one number, and line the numbers up in a new table.', steps: [
  ['Without groups, summarise squashes the whole table into one row.', 'menu |>\n  summarise(avg_price = mean(price, na.rm = TRUE))'],
  ['Add group_by and you get one row per kind. The food average is 9 because the missing price is skipped.', 'menu |>\n  group_by(kind) |>\n  summarise(avg_price = mean(price, na.rm = TRUE))'],
  ['The skipped value is easy to miss. Count the real numbers next to the mean.', 'menu |>\n  group_by(kind) |>\n  summarise(\n    avg_price = mean(price, na.rm = TRUE),\n    used = sum(!is.na(price))\n  )'] ],
  trap: ['Forget na.rm = TRUE and one missing price wipes out the whole average.', 'menu |>\n  group_by(kind) |>\n  summarise(avg_price = mean(price))'] },
group2: { idea: 'You cannot filter on a total until the total exists. Summarise first, then filter the summary.', steps: [
  ['Ask for two summaries at once. n() counts rows, and the mean skips the missing tip.', 'orders |>\n  group_by(shop) |>\n  summarise(\n    orders = n(),\n    avg_tip = mean(tip, na.rm = TRUE)\n  )'],
  ['orders is now a real column, so filter can use it.', 'orders |>\n  group_by(shop) |>\n  summarise(\n    orders = n(),\n    avg_tip = mean(tip, na.rm = TRUE)\n  ) |>\n  filter(orders >= 2)'] ],
  trap: ['Filter before summarising and you drop orders, not shops. Both shops stay, and the North order with no tip is lost.', 'orders |>\n  filter(tip >= 1) |>\n  group_by(shop) |>\n  summarise(orders = n())'] },
group3: { idea: 'A share is one row\'s number divided by the total of the column.', steps: [
  ['Get the total. This is a single number.', 'sum(counts$sold)'],
  ['Divide the whole column by it. R repeats the one number for every row.', '100 * counts$sold / sum(counts$sold)'],
  ['Inside mutate you can use column names directly, and sum still covers the whole column.', 'counts |>\n  mutate(pct = 100 * sold / sum(sold))'] ],
  trap: ['If the table is still grouped, sum covers only that group, and every share becomes 100.', 'counts |>\n  group_by(item) |>\n  mutate(pct = 100 * sold / sum(sold))'] },
join1: { idea: 'A join matches rows from two tables on a shared column. The kind of join decides what happens to rows with no match.', steps: [
  ['inner_join keeps only matches. East sold nothing, so it disappears.', 'shops |>\n  inner_join(sales, by = "shop")'],
  ['left_join keeps every row of the table on the left. East stays, with a missing sale_id.', 'shops |>\n  left_join(sales, by = "shop")'],
  ['Now count two ways. n() counts rows, so East gets 1. Counting the filled-in ids gives East the 0 you want.', 'shops |>\n  left_join(sales, by = "shop") |>\n  group_by(shop) |>\n  summarise(\n    rows = n(),\n    sales = sum(!is.na(sale_id))\n  )'] ],
  trap: ['Swap the tables and "left" protects the wrong one. East is gone again.', 'sales |>\n  left_join(shops, by = "shop")'] },
join2: { idea: 'To find rows with no partner, ask "is this value in the other table?" and keep the ones that say no.', steps: [
  ['%in% checks each value against the other column.', 'sales$shop %in% shops$shop'],
  ['! flips every answer, so filter keeps the ones not found. West is not a shop we know.', 'sales |>\n  filter(!shop %in% shops$shop)'],
  ['anti_join is the same idea in one word: keep rows with no match in the other table.', 'sales |>\n  anti_join(shops, by = "shop")'] ],
  trap: ['Direction matters. Start from shops and you ask a different question: which shops have no sales? Here, none.', 'shops |>\n  anti_join(sales, by = "shop")'] },
join3: { idea: 'When the number is in one table and the label is in another, join first, then group by the label.', steps: [
  ['sales does not know about cities. After the join, each sale carries its city.', 'sales |>\n  inner_join(shops, by = "shop")'],
  ['Now city is an ordinary column, so group by it. North and South land in the same pile.', 'sales |>\n  inner_join(shops, by = "shop") |>\n  group_by(city) |>\n  summarise(sales = n(), avg_amount = mean(amount))'] ],
  trap: ['If the label table lists a shop twice, every sale there is doubled. Count rows after a join: here 4 sales turned into 6.', 'sales |>\n  inner_join(bind_rows(shops, head(shops, 1)), by = "shop") |>\n  nrow()'] },
an1: { idea: 'min_rank gives each row its place. Add group_by and the places start again inside every group.', steps: [
  ['Rank everything together. desc makes the biggest number 1. The two 9s tie and share the better place, the way sports do it.', 'shops |>\n  mutate(place = min_rank(desc(sold)))'],
  ['Group by city first and each city gets its own number 1. Every row stays, because this is mutate and not summarise.', 'shops |>\n  group_by(city) |>\n  mutate(place = min_rank(desc(sold))) |>\n  ungroup()'] ],
  trap: ['Without desc, the smallest number comes first, so the slowest shop looks like the winner.', 'shops |>\n  group_by(city) |>\n  mutate(place = min_rank(sold)) |>\n  ungroup()'] },
an2: { idea: 'To compare a row with the one before it, slide the column down by one so the two values sit side by side.', steps: [
  ['str_sub keeps part of the text, here characters 1 to 4, the year. A longer slice keeps the month too.', 'str_sub(sales$day, 1, 4)'],
  ['Say the monthly totals are 7, 2 and 12. lag slides them down one row, so each month sits beside the month before.', 'm <- data.frame(month = c("Jan", "Feb", "Mar"), cups = c(7, 2, 12))\nm |>\n  mutate(before = lag(cups))'],
  ['Subtract to get the change. The first row has nothing before it, so it is missing.', 'm |>\n  mutate(change = cups - lag(cups))'] ],
  trap: ['lag trusts the order of the rows. Sort by date first, or you compare the wrong months.', 'm |>\n  arrange(cups) |>\n  mutate(change = cups - lag(cups))'] },
an3: { idea: 'A running total adds each row to everything above it.', steps: [
  ['cumsum walks down the column: 5, then 5 + 8, then 13 + 3, and so on.', 'cumsum(sales$cups)'],
  ['Put it in the table with mutate.', 'sales |>\n  mutate(so_far = cumsum(cups))'],
  ['Group first and the total starts again for each shop.', 'sales |>\n  group_by(shop) |>\n  mutate(shop_so_far = cumsum(cups)) |>\n  ungroup()'] ],
  trap: ['The last running total should equal the plain sum. If it does not, rows were missing or out of place.', 'sum(sales$cups)'] },
an4: { idea: 'To judge a row against its group, the group\'s number has to sit on the same row. A grouped mutate puts it there.', steps: [
  ['summarise gives one row per item. That is too short to compare with six rows.', 'waits |>\n  group_by(item) |>\n  summarise(usual = mean(minutes))'],
  ['mutate works out the same means, but keeps every row and repeats the group\'s mean on each.', 'waits |>\n  group_by(item) |>\n  mutate(usual = mean(minutes)) |>\n  ungroup()'],
  ['Now compare row by row. A 10 minute tea is slow for tea, though it would be quick for a salad.', 'waits |>\n  group_by(item) |>\n  mutate(limit = mean(minutes) + sd(minutes)) |>\n  ungroup() |>\n  filter(minutes > limit)'] ],
  trap: ['One overall average misses the point: it flags every salad and lets the slow tea through.', 'waits |>\n  filter(minutes > mean(minutes) + 1)'] },
an5: { idea: 'A line needs two numbers: slope (how much y moves when x goes up by 1) and intercept (y when x is 0). Least squares finds the pair that fits best.', steps: [
  ['Read the formula as "iced explained by temp". lm skips the day with a missing value.', 'fit <- lm(iced ~ temp, data = days)\ncoef(fit)'],
  ['coef has two named numbers. Double brackets pull one out by name. Each extra degree sells about 0.35 more iced drinks.', 'round(coef(fit)[["temp"]], 3)'],
  ['Use the line to guess for 25 degrees.', 'round(coef(fit)[["temp"]] * 25 + coef(fit)[["(Intercept)"]], 1)'],
  ['To make a one-row table, name each column and give it one value.', 'data.frame(\n  per_degree = coef(fit)[["temp"]],\n  at_zero = coef(fit)[["(Intercept)"]]\n)'] ],
  trap: ['The outcome goes on the left of ~. Swap them and you get a different line that answers a different question.', 'coef(lm(temp ~ iced, data = days))'] },
final1: { idea: 'You know every piece already. The skill here is the order: clean the rows, squash them to one row per shop, then attach that to the list of shops.', steps: [
  ['Turn a rating into yes or no. A missing rating stays missing, which is what you want: it is neither good nor bad.', 'sales$stars <= 2'],
  ['TRUE counts as 1, so the mean of yes and no is a share. North has 1 bad rating out of 2, so 0.5.', 'per <- sales |>\n  group_by(shop) |>\n  summarise(\n    sales = n(),\n    bad = mean(stars <= 2, na.rm = TRUE)\n  )\nper'],
  ['Attach it to the full list with a left join, so East stays. Then fill only the count with 0. Its share stays missing, because there is nothing to average.', 'df <- shops |>\n  left_join(per, by = "shop") |>\n  mutate(sales = coalesce(as.numeric(sales), 0))\ndf'],
  ['Last piece: add across columns by simply adding them.', 'df |>\n  mutate(staff = am + pm)'] ],
  trap: ['Do not fill every gap with 0. That would claim East had 0% bad ratings, when it had no ratings at all.', 'df |>\n  mutate(bad = coalesce(bad, 0))'] }
};
