<style>
  .wrapper {
    width: 1040px;
    max-width: 100%;
    margin: 0 auto;
  }

  /* Title and navigation */
  .wrapper header {
    position: static;
    float: none;
    width: 100%;
    padding: 0;
    display: flex;
    align-items: baseline;
    flex-wrap: wrap;
    gap: 16px 40px;
  }

  .wrapper header h1 {
    margin: 0;
    font-size: 28px;
    font-weight: 700;
  }

  .wrapper header p:has(> a) {
    margin: 0;
    line-height: 1.5 !important;
  }

  .wrapper header p a,
  .wrapper header p a span {
    font-size: 18px !important;
    font-weight: 700 !important;
    color: #000 !important;
  }

  .wrapper header p a:hover {
    text-decoration: underline;
  }

  /* Remove empty spacing in the old sidebar */
  .wrapper header > p:not(:has(a)),
  .wrapper header > h2 {
    display: none;
  }

  /* Main content */
  .wrapper section {
    float: none;
    width: 100%;
    max-width: 850px;
    margin: 120px auto 0;
    padding: 0;
    border: none;
  }

  /* Biography */
  .bio {
    display: grid;
    grid-template-columns: 24% minmax(0, 1fr);
    column-gap: 30px;
    row-gap: 18px;
    align-items: start;
    font-size: 18px;
    line-height: 1.55;
    color: #333;
  }

  .bio img {
    grid-column: 1;
    grid-row: 1 / 3;
    width: 100%;
    max-width: 205px;
    height: auto;
    border-radius: 12px;
    margin: 6px 0 0;
  }

  .bio p {
    grid-column: 2;
    font-size: 18px;
    line-height: 1.55;
    margin: 0;
    text-align: justify;
    text-align-last: left;
    text-justify: inter-word;
    -webkit-hyphens: auto;
    hyphens: auto;
    text-wrap: pretty;
  }

  /* Mobile layout */
  @media screen and (max-width: 680px) {
    .wrapper header {
      gap: 16px 65px;
    }

  @media screen and (min-width: 769px) {
    .wrapper header h1 {
        margin-right: 45px;
      }
    }
    
    .wrapper header h1 {
      width: 100%;
    }

    .wrapper section {
      margin-top: 50px;
    }

    .bio {
      display: block;
    }

    .bio img {
      display: block;
      width: 55%;
      margin: 0 auto 24px;
    }

    .bio p {
      margin-bottom: 1em;
    }
  }
</style>

<div class="bio" lang="en-GB">
  
  <img
    src="{{ '/img_2577-2.jpg' | relative_url }}"
    alt="Elias Nosrati"
  />

  <p>
    I am a social scientist working at the University of Oslo and
    the Fafo Institute for Labour and Social Research. Prior to
    returning home to Oslo, I trained in social, political, and
    economic sciences at the University of Cambridge and was a
    Junior Research Fellow at the University of Oxford.
  </p>

  <p>
    My work engages with a wide range of topics in the fields of
    political economy and public policy, including the institutional
    determinants of inequality, shifting welfare state regimes,
    optimal capital taxation, global macrofinance, and the broader
    mutations of capitalism in the twenty-first century.
  </p>

</div>
