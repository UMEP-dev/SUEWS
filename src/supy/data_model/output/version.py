"""Output data-contract version management."""

CURRENT_OUTPUT_VERSION: str | None = "8.0.0-dev.1"

# Version -> contract digest: frozen releases, then at most one development
# version (MAJOR.MINOR.PATCH-dev.N), which is packaged but never published.
OUTPUT_VERSIONS: dict[str, str] = {
    "1.0.0": "sha256:742bf9f81da50dcfbeefada59fc32cc2ef62b88ae46b0ae7517e148a9d414ca0",
    "1.1.0": "sha256:cb083b648318a831784a15165cbcda53a509acc881d508d7dacc4aeb1e89c066",
    "1.1.1": "sha256:da6fccae0df185365141eb35d7c23ee55e2e1287e7f869799d9457dc22683498",
    "1.1.2": "sha256:71928fd2a0efcdacf594443c94a0712ac1ac9b9d51a2eebb50fba62f91d48e31",
    "1.1.3": "sha256:97b9038bdaab8d3cd5a2a29bbb900f8c29be77cbc8de34cbd52876bb78107463",
    "1.1.6": "sha256:f6e072ed0460aa554425814f4c953cd005e4848ab690ef13907df327ca7bc5ce",
    "1.1.7": "sha256:291af80c2d871df639fb377171562bf33deb2f9f0fbde3199f22000147250afc",
    "1.1.8": "sha256:0c39af71535be170d07967a6c2e36e0d23ef21a20d75132444c627167368f9c4",
    "1.1.9": "sha256:a0ac5f8bb5d6342888abb786c166af1c3490494cc22e46894b468868dac1cd1c",
    "2.0.0": "sha256:cf7bf301a14366f94841eea2babb0904fee8f13b582b111c917acf67292aa12e",
    "2.1.0": "sha256:7902add16536c122491c5a218bf718c7e3d0eb6e66be923bd8e91d69497fa1f4",
    "3.0.0": "sha256:faf8070a43985d9b6cb9562dcb38bf326ac2368369743d921a9d316b1ff25b5f",
    "3.1.0": "sha256:5bb7efe9fbb7491dd5abbbd01cd1489058bfeda23c102e5b1a1eb846cbc44535",
    "3.1.1": "sha256:d8eeb6820398ed5bdee9b2d64142fe182b114f9ae465d05a8259024574f85d96",
    "4.0.0": "sha256:24e18a3035d2fd86b75b77f87e2332612e9129c66f548046c05e9b6d72dd24a1",
    "4.0.1": "sha256:7540a73cf4b776188c11bdb5bec5a8968666f2421f2431dd4a8fa39bf6c26fde",
    "5.0.0": "sha256:cf2d880d44d0666c39bc06213b6cf365087c4cbe9f621adfe37c49b812324b3a",
    "6.0.0": "sha256:8f38f63b773734331a3eb19be235818cdf47147b66db93c9091ee5dbd9d0b2bc",
    "7.0.0": "sha256:aba9c46a0d6d46858451a3cd4efd2112de9008e617e4e9669d75fd127f9d4338",
    "8.0.0-dev.1": "sha256:787d4f726cea3f3551ad079a6386ba48f8d20ae6e3d0f8a8a44ed699f7aa5711",
}
