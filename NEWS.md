# topictable 0.1.0

* Initial CRAN release.
* `topic_table()` formats a data frame, a grouped data frame, or an existing topic table as Typst table source. Column headers repeat on every page, and topic columns repeat their group's value, with a continuation mark, at the top of each page the group continues onto.
* Topic columns can be shown at the left of the table, in repeating heading lines, as a mix of the two, or as Typst chooses at compile time (`topic_layout`). Groups that fit on a page are kept together (`topic_keep_groups`).
* `topictable_options()` and its option-group constructors hold reusable styling for rules, fonts, fills, alignment, insets, gutters, headers, topic columns, pages and figures. `NA` means none for an option that can be unset, and `NULL` always means not given.
* `topic_table_page_open()`, `topic_table_page_slot()` and `topic_table_page_close()` return Typst source that measures one or more tables to choose portrait or landscape pages and a shared topic layout.
* `typst_figure_rules()` returns the rules that let Quarto's table figures break across pages.
* `typst_escape()` and `typst_escape_df()` escape text so that Typst shows it literally.
