## About
This repository contains a Git exercise demonstrating how to resolve merge conflicts and compare algorithm performance.

Skills demonstrated:
- Git branching & merging
- Conflict resolution
- Performance comparison (NumPy vs loop)
-
- [![Review Assignment Due Date](https://classroom.github.com/assets/deadline-readme-button-22041afd0340ce965d47ae6ef1cefeee28c7c493a6346c4f15d667ab976d596c.svg)](https://classroom.github.com/a/-6bzyUN-)
# Git Exercise: Fix a Merge Conflict

1. Clone this repository to your local computer.

    git clone https://github.com/moran-teaching/hw4d-lokanawhitehat.git

2. In the local repo, run `git fetch --all` to get all branches.

    git fetch --all
    
3. On the main branch, inspect the file ``distance.py``.

    cat distance.py
    import numpy as np
import time


def distance(vector_a, vector_b):
    """
    Returns the Euclidean distance between two one-dimensional vectors
    """
    assert len(vector_a.shape) == 1
    assert vector_a.shape == vector_b.shape
    dim = vector_a.shape[0]
    return sum((vector_a[j]-vector_b[j])**2 for j in range(dim))**0.5
   
if __name__ == "__main__":
    dim = 20000
    start = time.time()
    d = distance(np.ones(dim), np.zeros(dim))
    end = time.time()
    print("Time:", end - start)
    assert np.isclose(d, np.sqrt(dim))


4. Switch to the ``origin/feature`` branch with ``git checkout origin/feature``, inspect the file ``distance.py``.

    git checkout origin/feature
cat distance.py

Note: switching to 'origin/feature'.

You are in 'detached HEAD' state. You can look around, make experimental
changes and commit them, and you can discard any commits you make in this
state without impacting any branches by switching back to a branch.

If you want to create a new branch to retain commits you create, you may
do so (now or later) by using -c with the switch command. Example:

  git switch -c <new-branch-name>

Or undo this operation with:

  git switch -

Turn off this advice by setting config variable advice.detachedHead to false

HEAD is now at aeeec30 implemented distance with numpy
import numpy as np
import time


def distance(vector_a, vector_b):
    """
    Returns the Euclidean distance between two one-dimensional vectors
    """
    assert len(vector_a.shape) == 1
    assert vector_a.shape == vector_b.shape
    dim = vector_a.shape[0]
    return ((vector_a - vector_b)**2).sum()**0.5
   
if __name__ == "__main__":
    dim = 20000
    start = time.time()
    d = distance(np.ones(dim), np.zeros(dim))
    end = time.time()
    print("Time:", end - start)
    assert np.isclose(d, np.sqrt(dim))

5. Run ``git log --oneline --graph --decorate --all`` and verify that the history looks similar to
```
* 4f4e651 (HEAD -> main, origin/main, origin/HEAD) add deadline
* 380b759 implemented distance with for loop
| * da263d7 (origin/feature) implemented distance with numpy
|/  
* ae98156 Initial commit
```
although your commit hashes will be different than above.



4. On both the ``main`` and ``origin/feature`` branch, in the command line, run ``python3 distance.py`` (or ``python distance.py``)
to see which code is faster. The time will be printed after running the command.
5. Merge the ``origin/feature`` branch on the ``main`` branch. First instance, you may switch to the main branch and run ``git merge origin/feature``. There will be a conflict because the same line was edited on both branches.
Resolve the conflict by keeping only the fastest code. You may type ``git status`` several times to get instructions on how to complete the merge. Some useful documentation on merge conflicts:      
<https://docs.github.com/en/pull-requests/collaborating-with-pull-requests/addressing-merge-conflicts/resolving-a-merge-conflict-using-the-command-line>    
<https://stackoverflow.com/questions/161813/how-do-i-resolve-merge-conflicts-in-a-git-repository>     
<https://stackoverflow.com/questions/38216541/visual-studio-code-how-to-resolve-merge-conflicts-with-git>

You may get kicked into a vim editor to write a message - see [Lecture 8](https://moran-teaching.github.io/website/lec-8/lecture-8.html#default-editors) for more info about vim.

    (base) sirilokana@MacBookAir hw4d-lokanawhitehat % python3 distance.py

Time: 6.508827209472656e-05
(base) sirilokana@MacBookAir hw4d-lokanawhitehat % git checkout main
python3 distance.py

Previous HEAD position was aeeec30 implemented distance with numpy
Switched to branch 'main'
Your branch is up to date with 'origin/main'.
Time: 0.004393100738525391

git checkout main
python3 distance.py


6. Once the merge is completed, verify with ``git log --oneline --graph --decorate --all`` that the commit history looks somethine like

```
*   79d5c20 (HEAD -> main) merged feature
|\  
| * da263d7 (origin/feature) implemented distance with numpy
* | 4f4e651 (origin/main, origin/HEAD) add deadline
* | 380b759 implemented distance with for loop
|/  
* ae98156 Initial commit
```
and verify that ``python distance.py`` runs without error with the fastest code.

     git merge origin/feature

Auto-merging distance.py
CONFLICT (content): Merge conflict in distance.py
Automatic merge failed; fix conflicts and then commit the result.

    cat > distance.py <<EOF
import numpy as np
import time

def distance(vector_a, vector_b):
    """
    Returns the Euclidean distance between two one-dimensional vectors
    """
    assert len(vector_a.shape) == 1
    assert vector_a.shape == vector_b.shape
    dim = vector_a.shape[0]
    return ((vector_a - vector_b)**2).sum()**0.5

if __name__ == "__main__":
    dim = 20000
    start = time.time()
    d = distance(np.ones(dim), np.zeros(dim))
    end = time.time()
    print("Time:", end - start)
    assert np.isclose(d, np.sqrt(dim))
EOF

git add distance.py

git commit -m "merged feature"


python3 distance.py



git push origin main:main





7. Finally, push your main branch to github, for instance with ``git push origin main:main``.

    code distance.py     # if using VS Code
# or
nano distance.py     # if using nano

8. The autograder should begin automatically after pushing. If it does not, go to the Action tab of the repo and manually trigger the autograde workflow.


