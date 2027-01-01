
# Contributing

  Contributions to LispBM are very welcome but as the project is
  growing larger we would like to ask contributors to follow the
  following guideline.

## Slow and methodical

   The overarching design principle of the core of LispBM can be
   summarized as "slow and methodical". The main goals of the runtime
   system core is to be reliable, sandboxed, safe and secure. At the
   same time the runtime system is doing a lot of very complicated
   operations such as process management and scheduling, garbage
   collection etc. These are things that should not be rushed. Changes
   should be motivated and planned, followed by rigorous testing.

   The core of LispBM is the source code in the /src and /include
   directories (excluding the extensions subdirectory).

   Outside of the core a faster and more easy-going approach is fine.

## Getting in touch

   If you have a good idea for a larger or more intrusive contribution
   please get in touch so that we can coordinate our efforts and
   align.  Use issues, or discussion functions in github for reaching
   out.

## How to submit

   Submit your contribution as a pull request on github.

## Bug reports

   Please file bug reports as an issue on github. If the bug has
   security implications please follow the procedure from SECURITY.md.

## Copyright and ownership

   1. RIGHT TO SUBMIT: The contributor must personally have the right to
      contribute the code.
   2. LICENSE COMPATIBILITY: The code submitted must be under a license
      compatible with GPL v3.
   3. Points 1 and 2 also apply to contributions including third party code
      as well as AI generated code. See sections **Third-party policy**
      and **AI policy** 
   
## Style

   The following are guidelines for styling of C code.

   Indentation: 2 spaces

   Naming:

     1. Functions, variables and types: snake_case.
     2. Macros and constants: UPPER_CASE.
     3. Type names are suffixed with `_t`.
     4. Public API is prefixed with `lbm_`
     5. Static internal names need no prefix.

## Comments

   Do not comment obvious things like `a = 5; // assign 5 to a`
   Comments should only be there for things that are genuinely tricky
   to grasp from just looking at the code. There are many examples of
   this in eval_cps.c.

   Bulk comments can also be added before a particularly tricky
   algorithm documenting the thinking leading up to its implementation
   and design.

## Testing

   We encourage contributors to include additional tests targeting
   the contributed code.

   At a minimum, the existing test-suites should be run on the code
   before issuing a pull request.

## Static analysis

   It is recommended that the static analysis tools (cppcheck, infer
   and scanbuild) are run on any contributions before issuing a pull
   request.

## Third-party policy

   Using third-party code is a great way to add value with little
   effort and in the Open Source world it is something we should
   endorse!

   1. Code in /src and /include directories (excluding the extensions
      subdir) should not contain any third party code! It must be
      entirely original and project natively developed code.

   2. In extensions and any code outside of the /src and /include
      third-party code is allowed and encouraged IF:
      
      - The license of the third-party software allows its use.
      - The THIRD-PARTY-NOTICES.md file is updated to reflect the inclusion
        of the third-party software.

## AI policy

   AI is a very helpful tool and it should be used to automate and
   speed up repetitive tasks. With AI we can move faster and get more
   functionality faster. Using AI assistance is allowed in the LispBM
   repository! 