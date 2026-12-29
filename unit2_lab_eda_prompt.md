# Unit 2 · How to write the prompt

> Superior Statistics · URJC
> Dataset: `burgo_stores.csv`.

The prompt below produced the script we use in class. It is about thirty lines,
and the reason it is short is that **the two long pieces of context are attached
rather than typed**: the data dictionary and the list of steps.

Attach files. Do not describe them. It is shorter, it cannot introduce a typo in
a column name, and when the file changes the prompt is still correct.

---

## The prompt

```text
I teach an introductory statistical-learning course in R to fourth-year
Economics students. They know regression from Econometrics but have written
very little or no R. I will show this script on a projector and explain it line by
line, so prefer the clear version over the clever one. The goal of this course
is for students to become familiar with statistical learning and R, not to become experts 
in the field, so the script cannot be longer than 200-300 lines.

BURGO is a fast-casual burger chain with 500 stores across Spain. Management
wants to know what drives its business and where to open new restaurants.
A candidate site does not exist yet, so it has no sales, no staff and no costs. 
Before modelling anything I need to know what is in the file and what is wrong with it.
The main outcome of interest (target variable) is annual sales but students might propose others.

Attached:
  - DATA_DICTIONARY.md — every column, its type and what it means
  - Unit2_EDA_steps.md — the fifteen steps I want, in order

Write one R script that carries out those fifteen steps on burgo_stores.csv, in
that order and numbered the same way. Every step must print output or draw a plot, 
except the comment-only steps.

Rules:
  - Use widely used, well-documented R packages. Avoid specialized or 
    experimental packages.
  - Do not define functions if they already exist in one widely used, well-documented 
    R package.
  - It must run top to bottom with no errors, with only the file path edited.
  - Never drop rows silently. If anything is excluded, print how many and why.
  - Do not fit a model, impute anything, or remove outliers. Report, do not fix.
  - Do not draw business conclusions. My students do that in class.

Return the script in one code block and nothing else. Document the code so it is
easy to follow.

How I will check it: it runs clean; every printed number can be traced back to a
column; and at the end I can say how many of the 500 stores went into each
result. If a check does not find what the dictionary says is there, tell me in a
comment rather than adjusting the check.
```

---

## The template — five questions

Every request worth making answers these five, in this order. Use it for any
unit, any dataset, any tool.

| | Question | In the prompt above |
|---|---|---|
| 1 | **Who is this for?** | A lecturer, students who barely know R, shown on a projector |
| 2 | **What decision does it serve?** | What drives its business and where to open new restaurants — and those sites do not exist yet |
| 3 | **What are you working with?** | Two attachments, and not one column name retyped |
| 4 | **What exactly do you want back?** | Fifteen steps, in order, one R script, one code block |
| 5 | **How will you know it is right?** | Runs clean · numbers traceable · row count accounted for |

Question 5 is the one almost everybody leaves out, and it is the one that turns
a request into a piece of professional work. Deciding in advance how you will
check an answer is also the only way to notice you have been given a bad one.

## Four things worth noticing

**Nothing here is about phrasing.** No "you are an expert data scientist", no
promise of a reward, no "think step by step". None of it would improve this
output. What improves the output is the attachment and question 5.

**Most of it is not about AI at all.** Questions 2, 3, 4 and 5 are what you would
write for a colleague, for a consultant, or for yourself in three weeks when you
have forgotten what you were doing. Nothing in them expires when the tools
change, which is why this is worth learning as a skill rather than as a trick.

**The steps do not name a single column.** They say *look for columns that are
other columns*, not *check whether sales equals transactions times ticket*. That
is deliberate twice over: the checklist then works for any dataset in the course,
and — more importantly — if the request names the traps, the class never gets to
find them. Say what to look for. Never say what you expect to be found.

**The last sentence is the most important one.** *If a check does not find what
the dictionary says is there, tell me rather than adjusting the check.* Without
it, a model that cannot reproduce a result will quietly weaken the test until it
passes. Write that sentence into every analytical request you make, including
the ones you make of yourself.

---

