# All that time

Long time no see. I haven't posted here for _a while_, but it's not due to
lack of ideas. On the contrary. So what's been happening?

This should've been titled "All that time spent on Graualizer", since
that's what took a few good years of my semi-professional life or _work
outside work._

<!-- TOC -->
- learnt about it in 2018 or 2019, check on GitHub
- from the perspective of a hands-on Erlang engineer I couldn't let such a
  project go to bitrot, so I started contributing
- thanks to Viktor Soderqvist and Josef Sveningsson and all the other
  folks who had patience to introduce me and review my patches, as well as
  the trust to give me committer rights
- thanks to folks from Lambda Days, who inspired me to pursue type
  theory and a lot of gratitude for being able to personally meet Simon
  Peyton Joes, John Hughes, Tim Sweeney, to name a few
- what was achieved:
    * Graualizer brought from "sometimes type checks without crashing" to
      "self-check without a single error", so 100% dogfooding
    * the GenServer message-passing demo from Elixir Conf Warsaw Lightning
      Talks and a few other presentations on the subject: Software Mansion
      and Pepsi meetups in Kraków, 
    * successful attempt to type check Elixir via Gradient
    * yet the limitations of the type system and amount of remaining work
      was overwhelming
- maybe story for another occasion, but maybe not;
  how our perception of the physical world is the foundation of mathematical intuitions:
  https://tomasp.net/blog/2018/alien-lambda-calculus/

However, the main topic of this post should be the achievements and the
learnings from Gradualizer: dealing with recursive types, ensuring runaway
operations terminate, adding initial support for maps, etc.

And, obviously, it should end with "Stay tuned".
<!-- end of TOC -->
