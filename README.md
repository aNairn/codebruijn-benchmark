## CoDeBruijn-Benchmark

Detailed Project Plan: Benchmarking Co-de-Bruijn Terms

Project Overview:
This project aims to empirically compare the performance of different term representations used in compilers and interpreters, with a focus on establishing whether the co-de-Bruijn representation is more efficient than alternatives.

Phase 1: Background Research & Design
1.1 Literature Review

Study the three core papers provided:

    McBride's co-de-Bruijn representation
    Charguéraud's locally nameless representation
    Pfenning & Elliott's higher-order abstract syntax (HOAS)

Additional reading:

    Classic de Bruijn indices representation
    Named representation with explicit substitutions
    Nominal techniques (if time permits)
;
1.2 Design Decisions

Implementation language: Haskell due to:

Strong type system for encoding invariants
Pattern matching for term manipulation
Good benchmarking infrastructure (criterion library)


Define scope: Choose a core calculus to implement

Recommendation: Start with simply-typed lambda calculus (STLC)
Extension options: System F, dependent types, or practical language features


Identify operations to benchmark:

Variable lookup/substitution
Beta-reduction
Alpha-equivalence checking
Type checking
Normalization
Scope management (weakening, strengthening)



Phase 2: Core Implementation
2.1 Common Infrastructure

haskell-- Define a common interface all representations must implement

    class TermRepresentation term where
    -- Core constructors
        var :: VarRef -> term
        abs :: term -> term
        app :: term -> term -> term

    -- Core operations
        subst :: term -> VarRef -> term -> term
        betaReduce :: term -> Maybe term
        alphaEquiv :: term -> term -> Bool
        typeCheck :: Context -> term -> Maybe Type
    
    -- Metrics
        termSize :: term -> Int
        scopeDepth :: term -> Int

2.2 Implement Each Representation
2.2.1 Named Representation (Baseline)

    haskelldata NamedTerm
        = NVar String
        | NAbs String NamedTerm
        | NApp NamedTerm NamedTerm

Implement with capture-avoiding substitution
Track performance of alpha-renaming
This serves as the "naive" baseline

2.2.2 De Bruijn Indices

    haskelldata DeBruijnTerm
        = DBVar Int
        | DBAbs DeBruijnTerm
        | DBApp DeBruijnTerm DeBruijnTerm

Implement shifting operations
Track when shifts are needed
This is the traditional "efficient" baseline

2.2.3 Locally Nameless

    haskelldata LocallyNamelessTerm
        = LNBVar Int           -- bound variables (de Bruijn)
        | LNFVar String        -- free variables (names)
        | LNAbs LocallyNamelessTerm
        | LNApp LocallyNamelessTerm LocallyNamelessTerm

Implement opening/closing operations
Track local closure invariant
Combines benefits of both approaches

2.2.4 Co-de-Bruijn (Main Focus)

    haskelldata CodeBruijnTerm
        = CBVar String
        | CBAbs Usage CodeBruijnTerm  -- Usage tracks which vars are used
        | CBApp CodeBruijnTerm CodeBruijnTerm

    data Usage = Used | Unused | UsagePattern [Usage]

Implement with explicit usage tracking
Key insight: know at each node which variables are relevant
Implement the "thinning" operations (order-preserving embeddings)

2.2.5 Higher-Order Abstract Syntax (HOAS)

    haskelldata HOASTerm
        = HOASVar String
        | HOASAbs (HOASTerm -> HOASTerm)  -- Use host language functions
        | HOASApp HOASTerm HOASTerm

Leverage Haskell's function space
Challenge: implement alpha-equivalence
May need weak HOAS or parametric HOAS

2.3 Correctness Testing

Implement property-based tests (QuickCheck)
Ensure all representations are observationally equivalent
Test properties:

* Substitution lemmas
* Beta-reduction preservation
* Alpha-equivalence is an equivalence relation
* Type preservation


Phase 3: Benchmarking Suite

3.1 Benchmark Categories
3.1.1 Micro-benchmarks
Test individual operations in isolation:

* Variable access at different depths
* Single substitution at various positions
* Alpha-equivalence on terms of varying similarity
* Weakening (adding unused variables)
* Strengthening (removing unused variables)

3.1.2 Macro-benchmarks
Test realistic usage patterns:

* Church numerals (nested abstractions)
* Long reduction sequences (SKI combinator chains)
* Type checking complex terms
* Normalization of System F polymorphic terms
* Scope traversal operations

3.1.3 Pathological Cases
Stress test representations:

* Very deep nesting (100+ levels)
* Very wide terms (100+ parallel applications)
* Terms with many free variables
* Terms with no free variables (closed terms)
* Repeated substitutions in same term

3.2 Benchmark Implementation
haskell-- Using criterion library
import Criterion.Main

benchmarkSuite :: IO ()
benchmarkSuite = defaultMain
[ bgroup "substitution"
[ bench "named/shallow"     $ nf (substNamed shallow) args
, bench "deBruijn/shallow"  $ nf (substDB shallow) args
, bench "locallyNameless/shallow" $ nf (substLN shallow) args
, bench "codeBruijn/shallow" $ nf (substCDB shallow) args
-- ... more variations
]
, bgroup "beta-reduction"
[ bench "named/church3"     $ nf (normalize named) church3
-- ... etc
]
]

3.3 Metrics to Collect

Time: execution time
Allocations: memory allocated
Traversals: how many times each node is visited
Asymptotic behavior: how performance scales with term size
Cache efficiency: (if doing low-level profiling)

3.4 Test Case Generation
haskell-- Generate equivalent terms in each representation

data TestTerm = TestTerm
{ ttNamed :: NamedTerm
, ttDeBruijn :: DeBruijnTerm
, ttLocallyNameless :: LocallyNamelessTerm
, ttCodeBruijn :: CodeBruijnTerm
, ttHOAS :: HOASTerm
}

-- Generators for different term shapes

genChurchNumeral :: Int -> TestTerm
genDeepNesting :: Int -> TestTerm
genWideApplication :: Int -> TestTerm
genRandomTerm :: Int -> Gen TestTerm  -- QuickCheck


Phase 4: Analysis & Visualization
4.1 Data Analysis

Generate performance comparison tables
Create scaling plots (term size vs. time)
Identify operations where co-de-Bruijn excels
Identify operations where it underperforms
Statistical significance testing

4.2 Visualization Tools
haskell-- Generate data for plotting
writeCSV :: FilePath -> BenchmarkResults -> IO ()

-- Create plots using Haskell (Chart)
```

### 4.3 Key Questions to Answer
1. **Is co-de-Bruijn faster for substitution?**
   - Hypothesis: Yes, because it avoids traversing unused parts
   
2. **How much overhead does usage tracking add?**
   - Compare construction time vs. operation time savings
   
3. **Which operations benefit most from usage information?**
   - Substitution, weakening, type checking?
   
4. **How does performance scale?**
   - Linear? Logarithmic? Depends on term structure?

5. **Memory usage comparison**
   - Co-de-Bruijn stores more metadata—is it worth it?
```

Phase 5: Theoretical Analysis

### 5.1 Complexity Analysis
For each representation, formally analyze:
- Substitution: O(?)
- Beta-reduction: O(?)
- Alpha-equivalence: O(?)
- Normal form computation: O(?)

### 5.2 Prove Complexity Bounds
```
Theorem: Co-de-Bruijn substitution is O(n) where n = number of used variables
Proof: By induction on term structure, showing usage info allows skipping subtrees...
```

### 5.3 Worst-case vs. Average-case
- Identify when co-de-Bruijn has worst-case behavior
- Characterize "typical" terms in real programs
- Show co-de-Bruijn is better on average for realistic terms


Phase 6: Documentation & Writeup

### 6.1 Code Documentation
- Inline comments explaining invariants
- Module-level documentation
- Examples of each representation
- README with build/run instructions

### 6.2 Project Report Structure

1. **Introduction**
    - Motivation: why term representations matter
    - Research question: is co-de-Bruijn better?

2. **Background**
    - Explain each representation
    - Previous work and claims

3. **Methodology**
    - Implementation details
    - Benchmark design
    - Test case selection

4. **Results**
    - Present benchmark data
    - Statistical analysis
    - Visualization

5. **Discussion**
    - Interpret results
    - When to use each representation
    - Threats to validity

6. **Conclusion**
    - Summary of findings
    - Future work
    - Practical recommendations

## Technical

### Project Structure
```
codeBruijn-benchmark/
├── src/
│   ├── Representations/
│   │   ├── Named.hs
│   │   ├── DeBruijn.hs
│   │   ├── LocallyNameless.hs
│   │   ├── CodeBruijn.hs
│   │   └── HOAS.hs
│   ├── Operations/
│   │   ├── Substitution.hs
│   │   ├── Reduction.hs
│   │   └── TypeChecking.hs
│   ├── Benchmarks/
│   │   ├── Micro.hs
│   │   ├── Macro.hs
│   │   └── Pathological.hs
│   └── TestCases/
│       └── Generator.hs
├── test/
│   └── CorrectnessTests.hs
├── bench/
│   └── Main.hs
├── results/
│   ├── data/
│   └── plots/
└── docs/
└── README.md
```

## Development Workflow

Week 1-2: Research, read papers, design API
Week 3: Implement named + de Bruijn (baselines)
Week 4: Implement locally nameless
Week 5: Implement co-de-Bruijn (most complex)
Week 6: Implement HOAS + correctness tests
Week 7: Build micro-benchmarks
Week 8: Build macro-benchmarks
Week 9: Run benchmarks, collect data
Week 10: Analyze results, create visualizations
Week 11: Refine analysis, additional experiments
Week 12-13: (Stretch) Theoretical analysis
Week 14: Write report, polish code

## Key Challenges & Mitigations
ChallengeMitigationHOAS is hard to compareUse parametric HOAS or weak HOAS; focus on other representationsEnsuring correctnessExtensive property-based testing; cross-validate operationsFair benchmarkingUse criterion; warm up runs; isolate effects; measure allocations not just timeCo-de-Bruijn complexityStart with simple version; iterate; use McBride's paper as guideScope creepDefine minimal viable product; clearly mark stretch goals
Success Criteria
## Minimum Viable Product

✓ Implement 4 representations (named, de Bruijn, locally nameless, co-de-Bruijn)
✓ Implement core operations (subst, beta-reduce, alpha-equiv)
✓ Correctness test suite passing
✓ Basic benchmark suite (10+ benchmarks)
✓ Performance comparison showing when co-de-Bruijn excels
✓ Written report with results and analysis

## Stretch Goals

Implement HOAS representation
Formal complexity proofs
Extend to System F or dependent types
Optimize implementations based on profiling
Publish results as a library/tool

## Resources
Libraries (Haskell)

criterion: benchmarking
QuickCheck: property testing
deepseq: force evaluation for accurate timing
Chart or plot: visualization (or use external tools)

## External Tools

R or Python for statistical analysis
LaTeX for formal proofs (if doing theoretical work)
Git for version control
CI for regression testing






####################################################################################################################################################
## Getting started

To make it easy for you to get started with GitLab, here's a list of recommended next steps.

Already a pro? Just edit this README.md and make it your own. Want to make it easy? [Use the template at the bottom](#editing-this-readme)!

## Add your files

- [ ] [Create](https://docs.gitlab.com/ee/user/project/repository/web_editor.html#create-a-file) or [upload](https://docs.gitlab.com/ee/user/project/repository/web_editor.html#upload-a-file) files
- [ ] [Add files using the command line](https://docs.gitlab.com/topics/git/add_files/#add-files-to-a-git-repository) or push an existing Git repository with the following command:

```
cd existing_repo
git remote add origin https://gitlab.cis.strath.ac.uk/gvb22143/cs408-co-de-bruijn-diss.git
git branch -M main
git push -uf origin main
```

## Integrate with your tools

- [ ] [Set up project integrations](https://gitlab.cis.strath.ac.uk/gvb22143/cs408-co-de-bruijn-diss/-/settings/integrations)

## Collaborate with your team

- [ ] [Invite team members and collaborators](https://docs.gitlab.com/ee/user/project/members/)
- [ ] [Create a new merge request](https://docs.gitlab.com/ee/user/project/merge_requests/creating_merge_requests.html)
- [ ] [Automatically close issues from merge requests](https://docs.gitlab.com/ee/user/project/issues/managing_issues.html#closing-issues-automatically)
- [ ] [Enable merge request approvals](https://docs.gitlab.com/ee/user/project/merge_requests/approvals/)
- [ ] [Set auto-merge](https://docs.gitlab.com/user/project/merge_requests/auto_merge/)

## Test and Deploy

Use the built-in continuous integration in GitLab.

- [ ] [Get started with GitLab CI/CD](https://docs.gitlab.com/ee/ci/quick_start/)
- [ ] [Analyze your code for known vulnerabilities with Static Application Security Testing (SAST)](https://docs.gitlab.com/ee/user/application_security/sast/)
- [ ] [Deploy to Kubernetes, Amazon EC2, or Amazon ECS using Auto Deploy](https://docs.gitlab.com/ee/topics/autodevops/requirements.html)
- [ ] [Use pull-based deployments for improved Kubernetes management](https://docs.gitlab.com/ee/user/clusters/agent/)
- [ ] [Set up protected environments](https://docs.gitlab.com/ee/ci/environments/protected_environments.html)

***

# Editing this README

When you're ready to make this README your own, just edit this file and use the handy template below (or feel free to structure it however you want - this is just a starting point!). Thanks to [makeareadme.com](https://www.makeareadme.com/) for this template.

## Suggestions for a good README

Every project is different, so consider which of these sections apply to yours. The sections used in the template are suggestions for most open source projects. Also keep in mind that while a README can be too long and detailed, too long is better than too short. If you think your README is too long, consider utilizing another form of documentation rather than cutting out information.

## Name
Choose a self-explaining name for your project.

## Description
Let people know what your project can do specifically. Provide context and add a link to any reference visitors might be unfamiliar with. A list of Features or a Background subsection can also be added here. If there are alternatives to your project, this is a good place to list differentiating factors.

## Badges
On some READMEs, you may see small images that convey metadata, such as whether or not all the tests are passing for the project. You can use Shields to add some to your README. Many services also have instructions for adding a badge.

## Visuals
Depending on what you are making, it can be a good idea to include screenshots or even a video (you'll frequently see GIFs rather than actual videos). Tools like ttygif can help, but check out Asciinema for a more sophisticated method.

## Installation
Within a particular ecosystem, there may be a common way of installing things, such as using Yarn, NuGet, or Homebrew. However, consider the possibility that whoever is reading your README is a novice and would like more guidance. Listing specific steps helps remove ambiguity and gets people to using your project as quickly as possible. If it only runs in a specific context like a particular programming language version or operating system or has dependencies that have to be installed manually, also add a Requirements subsection.

## Usage
Use examples liberally, and show the expected output if you can. It's helpful to have inline the smallest example of usage that you can demonstrate, while providing links to more sophisticated examples if they are too long to reasonably include in the README.

## Support
Tell people where they can go to for help. It can be any combination of an issue tracker, a chat room, an email address, etc.

## Roadmap
If you have ideas for releases in the future, it is a good idea to list them in the README.

## Contributing
State if you are open to contributions and what your requirements are for accepting them.

For people who want to make changes to your project, it's helpful to have some documentation on how to get started. Perhaps there is a script that they should run or some environment variables that they need to set. Make these steps explicit. These instructions could also be useful to your future self.

You can also document commands to lint the code or run tests. These steps help to ensure high code quality and reduce the likelihood that the changes inadvertently break something. Having instructions for running tests is especially helpful if it requires external setup, such as starting a Selenium server for testing in a browser.

## Authors and acknowledgment
Show your appreciation to those who have contributed to the project.

## License
For open source projects, say how it is licensed.

## Project status
If you have run out of energy or time for your project, put a note at the top of the README saying that development has slowed down or stopped completely. Someone may choose to fork your project or volunteer to step in as a maintainer or owner, allowing your project to keep going. You can also make an explicit request for maintainers.
