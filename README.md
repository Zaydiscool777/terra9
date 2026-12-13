this is an editor, inspired by ed!

---------------------------------------

an example of what it can do:
```ed
fhello
a
1
2
3
4
5
.
1,$w
3d
1,$p
1
2
4
5
```

it has a buffer that can be edited by around 20 commands,
and it also supports error handling, cutbuffer transfer,
substitution, and global command execution.
it also uses my custom parser i made from a while back.

How to run:
- either:
  - make sure you have `stack`
    (a haskell package manager, among other things) installed
  - download the git project
  - run `stack run`
- or:
  - download the release from github
  - `chmod +x` the executable
  - `./` the executable

the command supported are: `acdfghjkmpqrstwxy z!=`.
the command shown should act much like ed's, but there
are some general differences between theirs and mine.
for example, some commands send you to the beginning
of the part of the buffer modified, and some to the end.
also, addresses are much more simplified than in ed.
for example, `/` searches through the whole file,
rather than searching forward from the current address,
and `?` doesn't exist.

however, i would like to say: this is an *awesome* learning
experience. currently, i have a project that is just like
this one, but in c, and with the goal of replicating ed
both more completely, and more extendably (because it
will also support extensions! once it's done).
i will use this project to help finish my bigger one,
once terra is finished.

also, an ai disclaimer: once my brother gave me access to his
claude subscription (on sunday btw), i used it to fix the g command,
and to make addresses 1-indexed (like normal ed).

![alt text](image.png)

<!-- stack build --fast --ghc-options="-fno-code" -->
