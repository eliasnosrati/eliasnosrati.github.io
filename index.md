<style>
  @media screen and (min-width: 961px) {
    body {
      margin: 0;
      padding: 0 50px;
    }

    .wrapper {
      width: 100%;
      max-width: 1040px;
      min-height: 100vh;
      min-height: 100svh;
      margin: 0 auto;
      padding: 40px 0;
      box-sizing: border-box;
      display: grid;
      grid-template-columns: 270px minmax(0, 1fr);
      column-gap: 70px;
      align-content: center;
    }

    .wrapper > header {
      position: static;
      float: none;
      grid-column: 1;
      grid-row: 1;
    }

    .wrapper > section {
      position: static;
      float: none;
      width: auto;
      padding: 0;
      grid-column: 2;
      grid-row: 1 / 3;
      align-self: center;
    }

    .wrapper > footer {
      position: static;
      float: none;
      grid-column: 1;
      grid-row: 2;
    }
  }

  .bio {
    display: flow-root;
    font-size: 18px;
    line-height: 1.55;
    color: #333;
  }

  .bio img {
    float: left;
    width: 30%;
    max-width: 220px;
    min-width: 160px;
    height: auto;
    border-radius: 12px;
    margin: 6px 24px 12px 0;
  }

  .bio p {
    font-size: 18px;
    line-height: 1.55;
    margin: 0 0 1em;
    text-align: justify;
    text-align-last: left;
    text-justify: inter-word;
    -webkit-hyphens: auto;
    hyphens: auto;
    text-wrap: pretty;
  }

  .bio p:last-child {
    margin-bottom: 0;
  }

  @media screen and (max-width: 600px) {
    .bio img {
      float: none;
      display: block;
      width: 55%;
      margin: 0 auto 24px;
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
