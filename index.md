<style>
  @media screen and (min-width: 961px) {
    .wrapper {
      width: 1040px;
      max-width: 100%;
    }

    .wrapper section {
      width: calc(100% - 340px);
      float: right;
    }

    .bio {
      min-height: 0;
      padding-top: 215px;
      align-content: start;
    }
  }

  .bio {
    display: grid;
    grid-template-columns: 30% minmax(0, 1fr);
    column-gap: 24px;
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
    max-width: 220px;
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

  @media screen and (max-width: 680px) {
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
