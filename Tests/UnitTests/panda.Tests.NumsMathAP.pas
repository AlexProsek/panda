unit panda.Tests.NumsMathAP;

interface

uses
    SysUtils
  , panda.Tests.NDATestCase
  , panda.NumsAP
  , panda.NumsMathAP
  ;

{$I AsmDefs.inc}

type
  TRealMathFunction = function(const aA: TReal): TReal;
  TCmplxMathFunction = function(const aA: TCmplx): TCmplx;

  TBigRealMathTests = class(TNDATestCase)
  private
    procedure CheckRealReference(aFunc: TRealMathFunction; const aHex: String;
      aInput: Double = 0.5; aScale: Integer = 1152);
  published
    procedure TestCscReference;
    procedure TestSecReference;
    procedure TestSinhReference;
    procedure TestCoshReference;
    procedure TestTanhReference;
    procedure TestArcCscReference;
    procedure TestArcSecReference;
    procedure TestAddedFunctionsZero;
    procedure TestAddedFunctionsDouble;
    procedure TestHyperbolicTiny;
    procedure TestHyperbolicThreshold;
    procedure TestHyperbolicLarge;
    procedure TestAddedFunctionsSymmetry;
    procedure TestReciprocalTrigNearPoles;
    procedure TestReciprocalInverseEndpoints;
    procedure TestReciprocalInverseNearEndpoints;
    procedure TestReciprocalInverseLarge;
    procedure TestCscSingularity;
    procedure TestExpDbl;
    procedure TestExp96;
    procedure TestExp128;
    procedure TestExp160;
    procedure TestExp192;
    procedure TestExp256;
    procedure TestExp512;
    procedure TestExp1024;
    procedure TestExp4096;
    procedure TestExpThreeQuarters1024;
    procedure TestExpIntZero;
    procedure TestExpIntPositive128;
    procedure TestExpIntNegative128;
    procedure TestExpIntPrecision;
    procedure TestExpIntLarge;
    procedure TestLn128;
    procedure TestExp;
    procedure TestLn;
    procedure TestLog10;
    procedure TestPiDbl;
    procedure TestPi128;
    procedure TestPi256;
    procedure TestECachePrecision;
    procedure TestECacheConcurrent;
    procedure TestECacheIndependence;
    procedure TestPiCachePrecision;
    procedure TestPiCacheConcurrent;
    procedure TestPiCacheIndependence;
    procedure TestTanReference;
    procedure TestCotReference;
    procedure TestArcSinReference;
    procedure TestArcCosReference;
    procedure TestArcCotReference;
    procedure TestTan4096;
    procedure TestTrigZero;
    procedure TestInverseEndpoints;
    procedure TestInverseNearEndpoints;
    procedure TestRealTrigTiny;
    procedure TestRealTrigSymmetry;
    procedure TestTanCotNearPoles;
    procedure TestTanCotLarge;
    procedure TestTrigSingularities;
    procedure TestSinCosDbl;
    procedure TestSinCosHalf128;
    procedure TestSinCosTwo128;
    procedure TestSinCosLarge128;
    procedure TestRealSinCosZero;
    procedure TestRealSinCosDbl;
    procedure TestRealSinCosHalf128;
    procedure TestRealSinCosTwo128;
    procedure TestRealSinCosLarge128;
    procedure TestRealSinCosQuadrants128;
    procedure TestRealSinCosIdentity;
    procedure TestArcTanZero;
    procedure TestArcTanPrecision;
    procedure TestArcTanOne;
    procedure TestArcTanReciprocal;
    procedure TestArcTanThreshold;
    procedure TestArcTanExtreme;
    procedure TestArcTanTiny4096;
    procedure Exp128_DecimalStr;
    procedure Exp192_DecimalStr;
    procedure Sqrt128;
    procedure TestSqrtNearPowerOfTwo;
  end;

  TBigCmplxMathTests = class(TNDATestCase)
  private
    procedure CheckCmplxReference(aFunc: TCmplxMathFunction;
      const aReHex, aImHex: String; aScale: Integer = 1152);
    procedure CheckExpLogReference(aFunc: TCmplxMathFunction;
      const aReHex, aImHex: String);
  published
    procedure TestCscReference;
    procedure TestSecReference;
    procedure TestSinhReference;
    procedure TestCoshReference;
    procedure TestTanhReference;
    procedure TestArcCscReference;
    procedure TestArcSecReference;
    procedure TestAddedFunctionsAxes;
    procedure TestAddedFunctionsMixedPrecision;
    procedure TestAddedFunctionsSymmetry;
    procedure TestReciprocalTrigTiny;
    procedure TestReciprocalTrigNearPoles;
    procedure TestHyperbolicTiny;
    procedure TestHyperbolicLarge;
    procedure TestTanhLargeReal;
    procedure TestTanhNearPoles;
    procedure TestReciprocalInverseEndpoints;
    procedure TestReciprocalInverseCuts;
    procedure TestReciprocalInverseNearBranchPoints;
    procedure TestReciprocalInverseExtreme;
    procedure TestAddedFunctionsRoundTrips;
    procedure TestAddedFunctionsSingularities;
    procedure TestExpReference;
    procedure TestLnReference;
    procedure TestExpAxes;
    procedure TestLnAxes;
    procedure TestExpLnMixedPrecision;
    procedure TestLnQuadrants;
    procedure TestLnCutSides;
    procedure TestExpTiny;
    procedure TestExpLarge;
    procedure CmplxSqrt128;
    procedure TestArgZero;
    procedure TestArgAxes;
    procedure TestArgQuadrants;
    procedure TestArgEqualComponents;
    procedure TestArgMixedPrecision;
    procedure TestArgScaling;
    procedure TestArgTiny;
    procedure TestSinReference;
    procedure TestCosReference;
    procedure TestTanReference;
    procedure TestCotReference;
    procedure TestArcSinReference;
    procedure TestArcCosReference;
    procedure TestArcTanReference;
    procedure TestArcCotReference;
    procedure TestSin4096;
    procedure TestTrigAxes;
    procedure TestTrigMixedPrecision;
    procedure TestTrigSymmetry;
    procedure TestTrigRoundTrips;
    procedure TestInverseRealCuts;
    procedure TestInverseImaginaryCuts;
    procedure TestInverseNearBranchPoints;
    procedure TestTrigTiny;
    procedure TestInverseTiny;
    procedure TestInverseLarge;
    procedure TestArcCosNearRealCut;
    procedure TestSinCosLargeImaginary;
    procedure TestTanCotLargeImaginary;
    procedure TestTanCotNearPoles;
    procedure TestTrigSingularities;
  end;

implementation

uses
    panda.Tests.NumsAP
  , Classes
  , panda.NumsLowLvl
  ;

{$I panda.Tests.NumsMathAP.TrigRefs.inc}

// Independent references: Python Decimal at 1450 decimal digits.
// Pi uses Machin atan series; sin/cos use Taylor series. Hyperbolic
// values use Decimal exp; complex inverses use principal sqrt/log.
// Integers are Round(value * 2^4224). Real arguments: 1/2, or 2 for
// ArcCsc/ArcSec; complex arguments: 1/2 + i/4.
const
  cNewCsc =
    '215f8ee756d3b81e5f56559a4dc0231ffc49e15f5e4fd0aa94a0ad5556d77b00' +
    '40d81b07c9d647c37fe51ea3650a167f81afe9c34cd3846619cddd0557ec0c07' +
    'd92e5ddc1111dabcb8e41285a9d582981bfa297801f829e3d01996d9d58696d1' +
    '4982bb46ab6f3275ef20e9308f9a00168a9e4ff591a8f041b8c37e34460524fd' +
    '9ac1c65326bf0fa5816b42b12228ace4604624d95193148332816c4620b42129' +
    'f812c059c5f815fb4206b704e6fb529392e39bc320a0ec973b5d8600df64e20f' +
    'd1ad1f552481f3a66f09878e9bd535e5fd6d469af1e9fc8d24cae42f842667d8' +
    'a09adfb36cb8f5b9473cf7c450b0ce9cd8b2c6f5d06fd19c4d708279bdf31a22' +
    'c75851eaf131f73582eed03b78a9934239b44c1cc5243c6a37d18dc0c2e93a23' +
    '39f6752249d627b27ea4bc50a39bf419c71a09f0c8aba5ffe7dbf5ba80129a33' +
    'a7f75b290bbab5b3b1350f311f02e33e5f12e07515a010379994c7c341d94249' +
    '379d5f58d14df8599a9503d96a3212f7781320a4ade608c518308994b50b0299' +
    '681126c142841d92d748d9631195169bb031286ab7aff9342f4ccb32738e5e57' +
    '2243552b1bb4445f865a5276283276743ad95795b2faa658618f9edcf8de6503' +
    'abcb85460c94291959a5b84c58a0f72065ba53632fc537b2d6f1c3326c7e0309' +
    '51292392fd3a9ca35733d0fc673f17534354d172bffa4deaefe7220a8dd61601' +
    'd0d10f26272a1a859973b002158a7b847';
  cNewSec =
    '123b5dfbfd97b67a2fc6dde0cee70eecf7840eb05ffdf032c93e8618f804bf6d' +
    '015a288e1f65a1d5484c155bace34d5cd5d096887e55bf678f6d2351b9112011' +
    '2772a73f0112ac1b927d38e47d3148fe31bfe8d06eacb76418bf3b756975a054' +
    '921253a3f7d0614d49747ee66016440a063d78420513a87fee6b5eb6efa17dfb' +
    '39f8ff2ecadbf0f7e3fc9348af4447fa04099b3e59bc9ae7dba339bc5f29f5f2' +
    'b22b20e15de25af9a6958d40294a4ece4092e11363319cc500d9d05752874411' +
    '88481dd25d6fb8531e78f0ef55c8972506ecdadb4b11b086725e96017b0183b4' +
    '59e4f5145db4d11e44ad903ab5cba331655b90855cb5894dcdaca371460d78ff' +
    'afaa6bba8809a684210765aa32991ab1a4d43e5eb012bca3bc9239e545ff449f' +
    'd6ec8607dd88867711e595a33ba3f272d3ed1aab2422349d3b5fdecfa1a76bb5' +
    '46c544c1a27fa18abdd53758e4cd1cb07cfc246b5abfb40292b0e4a2c97dbc6d' +
    'b622752378bc0373acecd1dc0029e18809eb0da6d1b9985f08ce87e1d71dcdb8' +
    '7d813ef083ae8c3364b68fd6c225c29fb26c8b347b9e309b483c6b000229c953' +
    'e08e20b3f4790b54f2a02be8392c127f4a5373699a7adcd94f2197fdf88356d8' +
    '3377de5102cbaf9e50cda95f52eb7bf9a79843bfac6d2684c3018060a62b2ffa' +
    'a831b0fb9b3e755ed95dc3e46febce7df805cd94061e1b885dc9d9ba419ae595' +
    'f1bd2fc7374a9bbc9ab758244ecc249bc';
  cNewSinh =
    '8566807f31dcb651abc4abb0d7331125098518f0a1119e4efb00899c013357d9' +
    'dad851b4bb1444b8568399291378cb351f5b50c62c5b8e889d3ec9bd29346830' +
    'be6c48ac41cf18efb0892ad042af9603236c9ec7c17fefbbee15bbc6136ffd7c' +
    '37eb90fe2a1675d7ae56e6db7d8145e1a83319c9946403dd85f7357e500df64b' +
    '91aaae0ee2ee57c6c7a6fa556d1f8644e93e88ece6bf94b6758c9a0ac499531a' +
    '0c44c2a37293ee1d2a980f24698702bdb5bb22277d3c22a9135df91ef48e58e5' +
    '7e3d9e256c5af3907bfc6c2c2388d2f6beef2783f08b3e1dc55a5c038af619b1' +
    '360cb4a9cad47b9d2eb13fbde306373ce32d8fdabe61ada2ba557fea5b115df5' +
    '8a5147a6d5735d4249a282311044b8fc7f714b331534fe3076c84189ec728085' +
    '1eeffab703104faa862e465e73e0f5b1e67b29125b8295332f8a13a3e4223c26' +
    '5c4be7b5e2f2edd5ac454758787941d9d66004a205abbc923143394713eaefd2' +
    '1c1523cdd536abc57cc1d3b20eb05315655a5e446f4d963d99873d5e7b6b2c24' +
    'b32d6da998769858f263cdf19ba9c75a6a0f97af425e15f78f875e0a174d83d5' +
    '4f96653c7dff8913d6feb74f1a127a71462f34a755807e7910632dcbbc5d1751' +
    '470704cc8cdfdc6b3d1b1ab3a654951f51fbd6461c7528755efa67c1229c00d3' +
    '8cb7af498b1a64e73dc92633a9f97dd89a6f9b930f505239e7eb8bfdce2634d1' +
    '88a19caceb17522cd53973ef8b044bd1';
  cNewCosh =
    '120ac1862ae8d0645823a4f060800e88cecccd87b71f9a90ac94b72f462349af' +
    '2541d20c4edfde968e7eb42ce839ccde22a9208c6ca0663b2bef4ab43022df66' +
    '335942b02bc14c248cc700872ed6d90ecea4858d17272289fe4741557318c81d' +
    '1716abc61e6f48a01db7db9a663668d04c8605661adfbba71c28835ff01def0f' +
    '7ff494013b093ca2a70509c49fb81adb41386ecd9e34e5542b1e1c252b7a51f8' +
    '933fc4e5b82f920694e3d6c40e5923a4ecc8f85a8d6ef00bf7327bf55d785651' +
    '70285c77c188f968606adb12aeb17df1fb526e4db90f26d3f0577744fcf9406b' +
    '1ff678f0da0c3b6dd46f29d279b984ff71d687675cb6a4d7fc393d1f65927329' +
    '6c16048400f14ceb88afc79c779b8888eed585b78d3e3ce72c7b5945ee716ac7' +
    '7c013ec4332c936f14d8a8cb20079ae8dcd0358ed5fdb9e43e49251043b26aeb' +
    '4f8004c42e7e6421e9eb2987efdbaa74e4ad72332131c1882b63e1dae31c042d' +
    '20c07c61a5cead5787ab5ae7cd81f948e5069b61057d1ab21d268c3311a0b810' +
    '7fa85e0a07ad6368a399db77dc6ab8e22f1a58a83f7eb0a20bc3b637420c24f9' +
    'e2e4120f1209a9831db5e7577912d3fe0c7c36a5a35c6b8464c7a078293e5130' +
    'ceb298e6829f46dc2fb13bdeed86821dd2fd040443a72b4b87d8b7cb20479c3b' +
    '5b51cd92be46ddb442f071065cb3b4655851a46779c7afaab4825710e0a1e08e' +
    'abb522431f0710153f57049e204c2975c';
  cNewTanh =
    '764d4f5d5a2bcd944a3b887196c234e9f32657a0b7d69a412d9cbfa05b125dd7' +
    'c66c2c31491fa0870b99c8bf6345b19371fa2cbb00176f3d818bcff8252caccc' +
    '39c9e282c563acdb6b8c0c912a1ad3ec185be226fc2d52e0a17121b7e9840a54' +
    '9ab89e00218624a84a6369944430efa7a14eed82f65ef9e07bdfeee4a7eb033a' +
    '722f59811a75ed26efe2960aecf4e51bed0741acffac5c848103430f546c86f9' +
    '4df55499090d5d7785e8774d3455fe794968cbd9051d951c98ba9b2ddb73c3fd' +
    '69fa4b1a692df2a7d42bc9939b1f8dad51599b9bce8a6e70107aad2ced729fed' +
    'faa2a17b958235c9e6b7f384142ad6c916a7d7db72a3c9129d3507edfff16813' +
    '0c15bbd0d23b62ca92617d50fd1d4aa8ad6f2e362a95b76d1bf7b10686576d8a' +
    'f843e11cbc666f16ba383dbc56ec2006a665d1ed751eb6a0be804c211d99b72b' +
    '7a81c778d03487c09918257edad3b4cc4d3486003acc0d791166196556dd6dda' +
    '69e2a90702dec5291f26e3b666eb5305c9c75508311fc18381aeedefd194a107' +
    'a60677318efd337fa7c01327da3020eba368e081d54f29af32b85fba8491578a' +
    'c621c697ffb34bb9d5f405997f328a2ba11d0468991a3fa46fd1ce6f49989b94' +
    '8be4eb6bfc7585f423bf415298f3f7fd56aa6cbca9880bdf7ad504b2d4074715' +
    '76cd763bd140a039703d10c63f6dc5ee9276b944b2d9578656a093a972ca60cf' +
    '14ee7ca8a9da3e76694dcf9dcba8b451';
  cNewArcCsc =
    '860a91c16b9b2c232dd99707ab3d688b70ac3405b19a884d56b27f197cb7bcc1' +
    '8b86b0510978033e9fb8bbcd337c2cbccac75c494c3f62cf8a96239e48e12c2e' +
    '985923a441945484a2dd81f1197a9e475d54e879f8047a9e9ed047fce7066a6e' +
    '746a180ba832154430c5998bf342e77e8155a87b16427f5910918579683937bc' +
    '460ed51b536ddf950243936d3dc273b96841f78ec058e1d269e370afa0646448' +
    'ef5d78dedc7dbaadf64d9d5b31656ba821b5942ec979ded297befa1d655f0402' +
    '676fad174805170a792e3ea04a32e1dbe97287f9b8e564bad10e30fdf1b8f1ee' +
    '0e8c1965bb5158b563a1b43c5c71d81e737764b35835a6cd1ae36bc7ea1326ed' +
    'f35258ad90929f5c5c9c4b8f93595da92264b503c49698851d4e745de75b77e4' +
    'bf086340316e4113df428c196737499d4b755159e65c0598904eac4cd4859c42' +
    'e16a1cbaba52155dd2960f8fa6eb939da4b105d5d1e62f415b418a6af8991ccb' +
    '82923d5340a8b5b432573615c616055611a17d61c505448fb04bbc0b2926e76f' +
    '112cc4baf1f896d2bc62f023240e07e6c3ad4686c7383345e7d281e758945f50' +
    'c9b4a80d6a7f31c41afd90da3447d593bbcc643515b5d7c16cd26baee0e7eff3' +
    '6a40c64b34973a752567e8f96ba030133559b61a8e7591c662789c65b3b53e81' +
    '04aa7a930b19d5b4dea2ce8622ac586179d7fc788c52f56f2be33dcc40198494' +
    '864e144ed3d17a7ea5ffb80473bee20a';
  cNewArcSec =
    '10c152382d73658465bb32e0f567ad116e158680b6335109aad64fe32f96f798' +
    '3170d60a212f0067d3f71779a66f85979958eb892987ec59f152c473c91c2585' +
    'd30b247488328a90945bb03e232f53c8ebaa9d0f3f008f53d3da08ff9ce0cd4d' +
    'ce8d4301750642a88618b3317e685cefd02ab50f62c84feb221230af2d0726f7' +
    '88c1daa36a6dbbf2a048726da7b84e772d083ef1d80b1c3a4d3c6e15f40c8c89' +
    '1debaf1bdb8fb755bec9b3ab662cad750436b285d92f3bda52f7df43acabe080' +
    '4cedf5a2e900a2e14f25c7d409465c3b7d2e50ff371cac975a21c61fbe371e3d' +
    'c1d1832cb76a2b16ac7436878b8e3b03ce6eec966b06b4d9a35c6d78fd4264dd' +
    'be6a4b15b21253eb8b938971f26b2bb5244c96a07892d310a3a9ce8bbceb6efc' +
    '97e10c68062dc8227be851832ce6e933a96eaa2b3ccb80b31209d5899a90b388' +
    '5c2d4397574a42abba52c1f1f4dd7273b49620baba3cc5e82b68314d5f132399' +
    '705247aa681516b6864ae6c2b8c2c0aac2342fac38a0a891f60977816524dced' +
    'e22598975e3f12da578c5e046481c0fcd875a8d0d8e70668bcfa503ceb128bea' +
    '19369501ad4fe638835fb21b4688fab277798c86a2b6baf82d9a4d75dc1cfdfe' +
    '6d4818c96692e74ea4acfd1f2d74060266ab36c351ceb238cc4f138cb676a7d0' +
    '20954f5261633ab69bd459d0c4558b0c2f3aff8f118a5eade57c67b988033092' +
    '90c9c289da7a2f4fd4bff7008e77dc414';
  cNewCmplxCscRe =
    '1af118835fcd45dc19b7569cfaf6ab938f2c2220016cdb7128d6845b5d667081' +
    'acfce3f629d74ac71beb60aa081879dcceacc579b374f2be8e6e4766fe6e1412' +
    '4dac1ecfcf0c5b86ec6cebd1bb4d2a908353d590bee7c6c849c4e60eeca35edd' +
    '254df7d4adddecde2d5e2ddcd51e572efe997b11791dc08cd50f40d7f26c362b' +
    '9f88e772630d5f3fac5845ce0eaef821534bb4e148e4cdd34efbe327a72a1550' +
    '5b00291f4bb2daf659970ae3670b047f0d4d8bc591e280416c3c982deb890529' +
    'dd02c41f3f057b04b910f98da4737742ea554fd2aa44f221f92b96c963c6e085' +
    'ae1ee687f0688910dab6679b5b5bd44b04fde5467ac2f4005195de558cea3668' +
    '822ef46c36adfd7d3866a4b798e653f3eed56bc0b2c27fe0938ea12188245889' +
    '728ee05d3cab91dc9b3215b2f245ab1260c094f641673198ed7cfcef305b81f1' +
    '8eaf87310c7392f9b9c1f221d0f6a187398943498f98d03bb4b3aa5b7b9c50a6' +
    '265ba5c51cfb474b5c817a36d3d765ad41ef2b907cc18bfd7ac0442f3df01a87' +
    '4b7fe5b8d63cd636b4cba8d4a702393345e81ded89a624f6234e28add0e4b596' +
    '7e060c824bf09b368cf39ebd602dc867fc8d7a2ae9f9d237e8066fee83383ebc' +
    '8bcc84ec705257e45c49574f912eed31ee121443c68fb4193a45ac70431eac9f' +
    '32a0aa3dce01e68e7fbc297de6035ca9e06bcf123ebd6813c863703c97ec33aa' +
    'b13776410e8440a12b6258db8a91f688a';
  cNewCmplxCscIm =
    '-c141c31ef7c129039135c2dc1c12693fd3c801b556c8467f1919c6a67e25011' +
    '1884c840db15f6e26f6a02ad8656d2bda98d3a212ef82fc452919582e3349a54' +
    '0182738f48e6b6675fc79eb9a518dd7fb5bc644d51457e69b0959b221d5f3487' +
    'df3bc935097255874f318938233fb9b711c7bb2479f8e835a8c42887f004b019' +
    '485850c6234654e777a6ac6ebe4069a0b10cac00e23ab75f57977c4f522bc0d8' +
    '761543e72597dc7f3c42e47386375915d523eede660e8c89d9b21bd6be4ae41c' +
    '86f55e6e1ae8dd2332c07b5b68cedbd391eabb71024367e61f169b179a2fac81' +
    '88430be5ed7f1a5c5be58d8911a7a0f44f9ff0a3e3cfb8168674428c40dd6bea' +
    'b5463bd4574d025eb42afe72df456219809acffe37f5438328f7c90972e659ce' +
    'e76baecc2f9e4cf615c4a8e018506480e36d137cebec4f189a602cfdbc7c89f0' +
    'c2c32d8ec08ffd5b3c53e9596245d830b7263e226f5b99e3645e0e77d2cb9257' +
    '4125e2f4c83fe7e43341047ab2dcb9cdcf2cb8d6d6c447abdb47b22b8389834c' +
    '74cfb07376b681d0de984ca984857f7a597220030f786ed7f1d60da08743e24d' +
    '1c50f8d28518770ff7dc335d6e541e874b5a05508fe79b228ba2bfddf99723a7' +
    '00d56fcb134d3709345d73a4694eefba6d0ec115644207502077e28b9a4341cd' +
    'ddc96a869c0fd33df6deb01ce19d08d5bfbfe0544c0e57678728ade2ea732814' +
    '120faa45e993da4b8134f8a832b0c4660';
  cNewCmplxSecRe =
    '115da0fbfd722a4b92da4e5b9e8f4d38e1bf383c4cc9b56a31e1731199f121cb' +
    '1e62ad9bd045b6526c08ee9834b68bea57ff72afbe86956fe27268220a7bd2ce' +
    'f05167b120a3448b5ccb5ce08fbc4a14c46e68417f83b86bcf95a4775a2fa35c' +
    'd36646c1fb12322d5430245833e6ad11abfd23f05ddb4409c51603ddf1f37c1f' +
    '749c8afc49aa310fefb15416ffcf976f686d77bfd6f518bdc69cde02136431eb' +
    'd3e5c64dfa3404ab2100248daf578f8348c8c9c2b6c86121cf8574f541f8a7f9' +
    '6e68b1656c77af420c4a85bbaf68b945382377df6b6f5c0b8838b2fa62b15ec1' +
    '0e5bdf6d855219424532a0e17d754b9a176d98bb57c436996a1cfb828d2ea3f1' +
    'c90a43c6a8cb45124d6b4308d8c9cc855b96b5357bc03fdcf172c3232e5a3002' +
    '39beba12900dfd5450da2a0682b950375e06a9647d8bc12b0df287d1d3cab93b' +
    '0e08bc7ac29c0ce35052cc0e44d6fd0e71dc20c9b4c0807ac1ce0978227e01d7' +
    '7801d7e1eb22ed3b9065b5fdffa2438ea320b8f234a95a0b17c40344514e89ce' +
    '893d56cfe0403e8621bfc89dfaa1ff1e7e8a8317f592456dc28979c7df1041ec' +
    '026866c4416602931265766e4b5eb07687df4c819ebfd4c0095d6a0041d97704' +
    'f825b936697f1e7d0c7994750ef62ef80b7d540a8439d748d37a78c8e030e827' +
    '791bf52b6e5fdfc3ad9f94f56c18bef1313c004cfacbd66ee9dff37cd42a1cd1' +
    '63b1fc99ca95875c31059d84f19fc5c1f';
  cNewCmplxSecIm =
    '252d2ddace306b936e626b7146f819908b6fa32a41c2f12c259708e77d00fa55' +
    'b3ebd048af862260dbc1663b4406c1e32623a011a4854c04c929e677f61098cc' +
    '0bcda1361470ba414daffa16bfe30904734003816af9d540c7441f4785eb310c' +
    'ba3e5accffe9840ddd248fbef7ec760a868c9164f08ba703af37d9afdd4b6ef0' +
    '5385eecb200e19b9df6995fd61ccc53a4e6f5ce6c0f3a60d63455678b2aae92b' +
    '7802cc418bb3a1851d053dd15e4edcb21276d36f50ba4109c9f71ed9acc3516d' +
    '1c309379d416e2630b89621652e9b797ae2f065e4b54ebe30d279160bfc9f510' +
    'cf3e3a0311a8fc63d48c38d39c684bceb0c45e312f8e6759894510f842fc6332' +
    'c99c62247b71036fadc9863a5f08262bda95cd74d18f8dbdbbe34cd964a20448' +
    'c285d55ec4beec9e0736cba689a0b35757b48bd9d684ef56a4c5554a42d3f213' +
    'ce6bb8b1d5d2292e8806b5a6b72aaad57d7293e30224fa3bba5e2e753fa5dd1e' +
    'f9565a52315c2879750dcbdbd6c7f99f5922b42eb8fc4845337cb32ba89f406e' +
    '21bf16f2d9f21171b41a391448801d23352b36f6a29fd39606b4e6f7da9cf063' +
    'aa75880e3b51ddee20270064c701a94b0f09c5f00d26d2161a83f78991c6dd16' +
    'db6a043e5506c4a7000c95ab5301ffdd4ebeff3a1455a69335211c0bd9380e81' +
    '1a8121760de7f20b7871e0c29216e9d4244355336c0998ee98b1c97742a0f68d' +
    '0334ae46790ddf8afb30fee96f39ba07';
  cNewCmplxSinhRe =
    '8140d8752fdeebc7b18df934a10d700271411cd9c3f70978e06ca51b077b7bc0' +
    '22b59fa88ca5a91efda6af3ab7b7fcc777a8a02ffb0683c0d55d4ef885c17dbe' +
    '2dd19069caafea4a4fd37ddd60c6c19ab6b5cbac88b55137c697939a1e620871' +
    '3a4aad471faf04bc9af0b85ae66d26de3204aef91f6a451c3dda510c6ccc3b59' +
    '9a52ecc6d8f90f8ee42314ed53114a678f2b44998ea98e5a7bf1a4a18d1aa9ff' +
    '3fe8f186cd32e3318cb92b326c86e20f79c5fc8e25587855aa47844b74c0ca4e' +
    '958be74a24a696704dd66df81af77bc098d521b8969015a403d4d7e7c22e826b' +
    '5c338bb29288741f42f8acd112611f1d126f71a2a99860b15efe3a454ebecaba' +
    '595e579035b10597117757adc69ad81eb6767bd8a27e2267745eb00498a3a039' +
    'ba56cd1506212224ac33e6532ad8a883a8650c21da2547928a2283c619a98307' +
    '0139fc12c45ab680e55a94c3d40cfa6563200952a2e871237c13ee90f31717dd' +
    '4e7a7d64feaa58419d142bdf77c0c602923e85b245a92a31212615ff13aae551' +
    'd8231e463e1470b2ca58558af1c63a4f918710420c3a21e2a3287b47c616d767' +
    '4b460c21968f55299a94ba55b3aff4d35efc0b4bb3e0699c346e977984ca1655' +
    '827c0a11e9b756230a9dd1ff1dbd5b7ccd716fe0295c795ac28e46a2e2dd935e' +
    '5072d393cbdd3e62ac5db8fffb550eda84be17b4abf7226c83d806a68cd29b8d' +
    'c2d3f3d4dc92a31e6e7d9804601ccc73';
  cNewCmplxSinhIm =
    '476b2d1887ecf91b2a2403c67221a3a669baf8085a287cf4ba51ca646cbb13ac' +
    '52ba7c566400681ff967eb7ab966024337a3202a2173ace5bf8eeb74b7da1c62' +
    'fbb000e75dc9018db4ebad27e5421eb3d2c9cdb3b62960cef4451c55ce1e9782' +
    '2cbc593dab1637e41be561611119fa587370095326205923dd0ed1d771360a54' +
    'c2e6357432fecf56682e20df5a3157144accdabf79097ad35adc9c36dce0fda6' +
    'aef4f78ce05f81719eaba94b0fd4af19c0336e3ba1f1239aeedb513c15711358' +
    '835052962e1e4cf2319a8751709bdfb5d10d85f237bd6b61977ec445041690f1' +
    'c67d486035a1ec47247ac92aaea31757d8f38b60f0e9fdd91c8c7a2a1c403285' +
    'e72a9490ca66a1f5733942bc2c46d803f179e5aa7ea4de5c5d65e8d2931bd203' +
    'e5e2867c74b733f5955573858231b19cc451073152182d89611147652fc726bb' +
    'c93e4a2cf654118b8707e4a01066fde66793b28a5894a9b12639c282a250efc1' +
    '9ebb13c8a4ba9247d9a998ba299e0ba370759409c35c674aa3316cfb4a92479d' +
    '72754f3a3bf3498bd23ee3c796fd0915c577796feb76493d4f2bb9a37199a54c' +
    '455fde45036947ffe86288eda1e0189a85763b9356cb39f65715073afa9bdabf' +
    'e2d5ec53c206848ef42e1d5caed3f762bf6a54b924a35307e73f2bc19099a202' +
    '9099d251a17b92ace85d6a17c4a7ef30f7038ef762b18872a2575fc46d1776e9' +
    '06f98e07383829caf2af166b804145a0';
  cNewCmplxCoshRe =
    '117b2b862e35336b8a12f18639dea334ea02b063c250eb44a792a14546990623' +
    'a8398e8d7941a0e5d0ed9158674d6706087e2ccbfda79ee5a56cdbc6c81ed27b' +
    '10ac66e434e28869fc4d87811f9a595aa4b932f3695e78794bb121face75f6e3' +
    '7b78b5e79d6982b8336883f20acdb9537f9da64cd8ffa080a7835984b60a615f' +
    'db8a24f3681652bb73e22966322cb961250c0e58afe8ae776565513d7db85e45' +
    '9d9903638db490eea8e8b9cbce17889a4225c271f5106239d57e7d3eb759513e' +
    'f30b52f62ee99663e35a6403db77b99ed0b5e0da3c63788fb69af490a9f9e448' +
    '808ce9f68fb27096ce2a74914e77f624d2a936cbcb597f7e4338d6c1e72f0216' +
    '847fd1cdfad36935aab572afb99b540e714d8c526bcf7fae8472945137eb53d6' +
    '1a5dcd46d324fb154b9cc40f278c9b12da5bd692832f8ccc40e7839ec7ee0382' +
    'd6149fda9db18f8e5ab312f7aa33f7842768272d974c738e64e3a7427abb238c' +
    '1e85d6dc7a85489ebc4f104b62d9204d02c78b0920651afeae5564b3aefdca39' +
    '2873050f1bdaa5e93916ae5faeacf8a1cc9f7d145447e93202297c9af281ea69' +
    '8cf81cd0f31e3d3374ccbe808c7f50a7ef6f5ac0f17dec0c079269f700594ab8' +
    'd89496372521cff3453c4759ac936aba35ca9eb872e18e3a91d876da664edae5' +
    '3e645a1777ff97f8884e38333926bdac12608c054531364033bf432b1dc92af3' +
    'b87c3f6e36ef7b8ef1319538f8bb5ed7a';
  cNewCmplxCoshIm =
    '2100f829fd09f72a593e99a7e0abb1c11cf7b45c389a5834189d48bb3117f8d3' +
    'c0fb48196eb442054e25ed1d57eeae7033cafba99b42c298ead9d08838412169' +
    '28714e4b1cfaadd682b7f1f013db0a3ce172c1b8a41db2d1a7b7737f266fe283' +
    'b8c3efe8a2cfb2b412653693986a1124c4da95285791d187ff00199a0d8ffbe9' +
    '5429f53b3532cae9d61058054bf7084b3be2283a603650975f15a02a8041eebb' +
    'e120970941dc4262e9c0ee164098f7708d02c4d3b5c77cc976bf0409ceca91f3' +
    '43d60204c8aa504795de51468b1354d2961b7bf91ac363c7ffbf857a8578335e' +
    '9484b43f4bba8e391d0e6955239a18e90a4f3b8011f513298c8ca306503d9266' +
    '416672ed61f90702e912c7c50368978880693625c7504a8733b06e8092a1973d' +
    'e838d7e6e2107de0cfe7a2739ba05d0633258aa9f9d076383ae90537d7d01eee' +
    '45673ece201f4ed7f52ad7b014f63f7f698dacc0e8f0e5bc95f7fb641e745cf1' +
    'f50764a158b9c04f38b331910ea237638da7f358ea0047380e6d4f7bd5781db9' +
    'e3b44df1a269a746d410867b9912f7a7e1d00a3f34d6b8fe09475d2833988cb2' +
    '30bbe2d67763377d9f0c8c45fb52d79408b68fd51bbfcbb8fecb0cb67cd98c62' +
    '3b18ba009c13fc329676fa7b0a1166c41d2b9e5cb550ac170743f7e2ed9b8c95' +
    '79b8282ddf534cd3d27d7574f81177910ffb1c0c96a0c07cdf64f55bd0bffa3b' +
    '2ed73ac7d46d2b129e7ee14aae661906';
  cNewCmplxTanhRe =
    '7c48e4fa9f643398b3afb8469b2ac0ddef66089e7201a6b6489fc2e627f28636' +
    'fbd2ce799a712325e5fb55967c827be8c2dda313e5037a20fdec6372d3928029' +
    '080f7caac2887e035e3429a0181a7684b0d553268f2e3f58e4a08fc64a313f3a' +
    'f65417fae7466c23a4fdf7b5ba67a542040ee3b11e0a855dfeb894e5df4bf337' +
    '86e66169779efc1b5d300bd877307aae3432815e58aa88565afa7f6429452002' +
    '40f7e773835dabfa5243272bd3569ea743485e93ce1948054a8065e7aca7549d' +
    '736e2a8aa591863ceb6a7516c1e7c926ded1199a3612c40aa5b9067ffab6afcc' +
    '17ee86097319bad21b202f9a7de8bf7079c0b131841f1a44234f37897ca3e623' +
    '46b098724715e4d28f6042c2142bd2ce8591dfc339b942a1ffcab39adfa17400' +
    'ad73dea27215114c6a1357c4cb6c33796e3d3bc506cce428db1af50e7bf56971' +
    '8aa071b3df143b1c242b855550f3c1c906a007d9e78ffbbe7584336a2698f135' +
    '60b46aeab846b59a5df4a5ee2e5f90ad290ffbad217c2ba9123244eac00590fa' +
    '7a8ce53a00b97ab340fa0543efaf70d8329b5fa9062eb042bb1adc852ac01328' +
    'a30dfd2b9926e7feb3036bd433bf2794ff51c1d5a3f0b4cf46ac1dd618b10e24' +
    '8a26c088dbee42826c9fefb4e9cf1e9002ecf903294deaeb7d6b3032b9676fd1' +
    '15f7f70560aef2810b9e778859998c4afa01bca93a12260deea903a666d243c8' +
    'b51923d424b7522c7889ccb86a2faed9';
  cNewCmplxTanhIm =
    '32b3c31055ea9aeab99a8fc421b6d436290c50d0e1f60a594aa50e5b15cfd687' +
    'b83ee6174cce3d627ab16064ee55e55598901db4c04a7e9c9f378860432fccf8' +
    'bd6132d23c03676dd52a21ee9a1ce9c634c8080981536e8343d600859aeb7618' +
    'a8405f601f9dd538dca73cbdcac20b2a6a9ab9130617ba34863f1a1e57ece649' +
    'f7396e0a708e9a246699091cc3bb30f7822d129575421951cac33926907292f3' +
    '8757f68ea150d762fdf9665bf2d3da32a9ee12b6a6648939d03649ab27ed5b56' +
    'f5607a1e0d703ae721b038ef7c7d67f15d77407a87bd1421c1134bc7128cce5f' +
    '5713cdc945acdebc77b757c3cfc7d91875f47826613892fa9310e2b1f8057dc0' +
    '6d743b4bb6c26bb2b7a176fde7ceca1d0b44b4cbfe9e8bf1ebea1f578eaff74c' +
    'ecfcdedec4bebb1d13bc2ea30373ad9571ef799a7b7e6e7a0f155b6f2085f665' +
    '926e7922febf1d0b85242906ba034dd287eb8540ef2495078b859617017eaa82' +
    'd5514ad66d522d7327fd48fa8eebc2e76dd484a06e3d2dbef6791a2e81a965cc' +
    '8148ce18b0357a4b98bfa2b30be559d1b7356aa3c4b26a5aeba0ebf7cf587633' +
    '62edb7e1b6990f170ba542cc2eb64343af0a82779e0f29122b04e9ae2c49a709' +
    'a2619ccc987f49766c93ed6f3bcf0cc595f6d086c388cb983ff9bfa1a7033f48' +
    '5057ba22be74f07c2b5f50127d27236c1c102043a319717a80d3be1302e2c5a4' +
    '5d4c79753951b7543937f1b68270a95b';
  cNewCmplxArcCscRe =
    '1091a52c293cff822ab9374906032a3044426777c62ed6a030c722ea9a7aa452' +
    '870bcb672200624afbb55165eb7ab943d15e18c124c023fa9b075c1510c7a938' +
    '7db274676f02144040aeb69ac431bdd1df93f836c4d55fbb8abdb30f72994ddb' +
    'b985ca1c845e883edfc779e2bb445a7cb6b934ce5d2ac42f1e6997fddaad9dcf' +
    '091ebf3898621eda77f5e2c372da21407d4496fc4339cf87d1afc5c0fc304d53' +
    'dd96726a0ea8c428ca7442545622f4524d0bfc136ec052ab210c06789025eccc' +
    'd21e23f47b1c283037cfd4020dca34023e8916929fbe8a0b45d18de6b5cb4b02' +
    'e412fd0db39fd3f1893f9328fd20bdd367f7c45f4191a81f2526750c884bcf67' +
    '9f7126782249a81a574fe40888e2e9433401cd9653459348b8570dbc930892ff' +
    '821a5b87f24675f65303192ab14eaa67dd6a8848bad57b859a68f462ad5da75a' +
    'b54a3dc21d188048966d50f5c0a79076139529e7fc67aaaf1fdac42020443fb9' +
    'b004a53200c18ed51be545079a51856a08b4c184e496af3631d088946a970bf7' +
    '41984d9a82a5fbe9ab6ff8190f78341b6eca222495d6ff06abefa6fccd7b9cb7' +
    '37d24537d35f47027b343c6a40e9c4307d959f56a6d8f87c4b5f8507cd95b624' +
    'e4b73ce0fae864617be2093e7c54c04d6ff32e96d7518a1816e4a4d52ae4bc0b' +
    'e92b041ddfa4e0b53542b6b60db0d4054e72fc430a73d875b78d73017437fe13' +
    '1672a864b35a2416817b5c5d51de95eb2';
  cNewCmplxArcCscIm =
    '-13b6ef038f2d634aa9fd85d910b3bf2d5682f17fe6295919bfc50d69d61a9c2' +
    '8031500a27afecac893f42c949f296d3463f1a244dbe630d8fcea56330a842c1' +
    'e90d76810929ede2a885d8fec11e801d59f8ebe86ee224df6302e38dfece7123' +
    '6c8c157c7707fffb571c19567550ce6f8f8d2400f10987540d546627a78817c4' +
    '0e2447ed7d8bd1e65a6c302cdea3a55c16c49e987b0ffd48041097b8aa769e16' +
    'e513feba72b16e3492c3b88986a2fec2c7c913727ed4d0b2508ab8587e61db09' +
    'e18185e876f61c61455460e5967e9943e5d18b98761978a18fc26ed938cdbdec' +
    '0d630633c92effe5087b83bc8561a3d559c3fb552da9dd705a5ca26d0a80bd19' +
    '69e22bf0071819509728ed2f7497f3f2c76d912ae4baed7a139cf336e31d52dd' +
    '2ebf7d0e037038b959bc6cb6756526f73ddb9224868e5ea2467cd575fa32ca16' +
    '03d8c9577ebeb54ec5f919f6ac523dac6399692a4ce4add411600f3f8c2a7dce' +
    'e1edaaf637dfd9cbe1e86b814b43b492e25cf5f02d18539e2672f0d78954026f' +
    '7f1c60a59a291dc8a71ad236c6a33da99f8d57339ebef0efebdde10a87399815' +
    'c93e03f527a181c87c83231acdca15b338e04a26512deddea6b797000e14045d' +
    '63eb4789fe24b371fdf2967281ebcf9cc51f32ab6e3aa25678af459e2ad2e61f' +
    '139a5968da91a790501162b298fb48a026ddd337be5b4228572bca3ae1fc25fa' +
    '9c5cc8a0c4687fecdc74ac3fb2747eb205';
  cNewCmplxArcSecRe =
    '89056281af018c46ddf95086a185969e0dde2494b1e22ee4f7a54ea2ce7cf11c' +
    '31d75a80fc61e50c23d51d08e2c8f1f94a7488c998bbe8c4ef4ca989ce28f103' +
    'ede42475d49bb989ddad1c270953fdb81ebf36019ab774233095a6ff8b7e618f' +
    'c4e1a65ab2adbbde95d92e7825830eb0186dac8b701b3b194b1b108e8dd1ca44' +
    '40408bc87427b117876c8e108ba54724647c76e80d6dacfa22adf5ff1e28579c' +
    'f4b143fbaaeced7d3ba4b2cc3200fdd39460fb55706871c5b67c86cf2dbe3f3a' +
    '146cc7fe264cc21bee8d7bc001f5656fd3c62ec32ec78d7c1611b48e7876259b' +
    'ea747b55f7f6cb0796ebea254349ab24dae9e825ef867274fe42f28f397c7e4f' +
    'e2e4a2868d1d5c6fa0d6a2262bdd84c8271145a6196a9503d27a8150858937b6' +
    '1b7371416fe363d66d9611a120bb365a0bb76f8205bc58700a5cbebba7b65f1d' +
    '4f9a7a0e5d6e3b9010ed1f52ea49b377b4c07301af37e2d214185d3ee5875ac7' +
    '876c64d9b5e133cad8b151c7ad29b961a9985fd705a4da4bf3daaadad203f6d9' +
    '1a017488ab8a05dd7e294ed874a6d5fd5e65b14af838a966f87d15e93203527e' +
    'dff9a4ab098925249db4ebea8e3b3db35a0b3734d391ff7f907ef28fc95c6d8b' +
    'f34e84d1ef3f6947b21727047d948b62a0da38e2364813d1b91f87de6cd3fac4' +
    '7b4f2ddb26ff75cb47bd00318cf7c8cf86583138fdbb58f20ad2894d7cccac8c' +
    '2bbfb6a145d22e13da4962383d53476c';
  cNewCmplxArcSecIm =
    '13b6ef038f2d634aa9fd85d910b3bf2d5682f17fe6295919bfc50d69d61a9c28' +
    '031500a27afecac893f42c949f296d3463f1a244dbe630d8fcea56330a842c1e' +
    '90d76810929ede2a885d8fec11e801d59f8ebe86ee224df6302e38dfece71236' +
    'c8c157c7707fffb571c19567550ce6f8f8d2400f10987540d546627a78817c40' +
    'e2447ed7d8bd1e65a6c302cdea3a55c16c49e987b0ffd48041097b8aa769e16e' +
    '513feba72b16e3492c3b88986a2fec2c7c913727ed4d0b2508ab8587e61db09e' +
    '18185e876f61c61455460e5967e9943e5d18b98761978a18fc26ed938cdbdec0' +
    'd630633c92effe5087b83bc8561a3d559c3fb552da9dd705a5ca26d0a80bd196' +
    '9e22bf0071819509728ed2f7497f3f2c76d912ae4baed7a139cf336e31d52dd2' +
    'ebf7d0e037038b959bc6cb6756526f73ddb9224868e5ea2467cd575fa32ca160' +
    '3d8c9577ebeb54ec5f919f6ac523dac6399692a4ce4add411600f3f8c2a7dcee' +
    '1edaaf637dfd9cbe1e86b814b43b492e25cf5f02d18539e2672f0d78954026f7' +
    'f1c60a59a291dc8a71ad236c6a33da99f8d57339ebef0efebdde10a87399815c' +
    '93e03f527a181c87c83231acdca15b338e04a26512deddea6b797000e14045d6' +
    '3eb4789fe24b371fdf2967281ebcf9cc51f32ab6e3aa25678af459e2ad2e61f1' +
    '39a5968da91a790501162b298fb48a026ddd337be5b4228572bca3ae1fc25fa9' +
    'c5cc8a0c4687fecdc74ac3fb2747eb205';

function ReferenceReal(const aHex: String; aP: Integer;
  aScale: Integer = 1152): TReal;
var n: TInteger;
begin
  if aHex[1] = '-' then
    n.Init(Copy(aHex, 2, Length(aHex) - 1), 16)
  else
    n.Init(aHex, 16);
  Result.Init(n, n.DigitCount);
  Result := Result.Mul2Exp(-aScale).BinaryRoundTo(aP);
  if aHex[1] = '-' then Result := -Result;
end;

type
  TPiEvaluationThread = class(TThread)
  private
    fP: Integer;
  protected
    procedure Execute; override;
  public
    Value: TReal;
    constructor Create(aP: Integer);
  end;

constructor TPiEvaluationThread.Create(aP: Integer);
begin
  inherited Create(True);
  fP := aP;
end;

procedure TPiEvaluationThread.Execute;
var i: Integer;
begin
  i := 0;
  while i < 8 do begin
    Value := EvalPi(fP + 64 * i);
    Inc(i);
  end;
  Value := EvalPi(fP);
end;

type
  TEEvaluationThread = class(TThread)
  private
    fP: Integer;
  protected
    procedure Execute; override;
  public
    Value: TReal;
    constructor Create(aP: Integer);
  end;

constructor TEEvaluationThread.Create(aP: Integer);
begin
  inherited Create(True);
  fP := aP;
end;

procedure TEEvaluationThread.Execute;
var i: Integer;
begin
  i := 0;
  while i < 8 do begin
    Value := EvalE(fP + 64 * i);
    Inc(i);
  end;
  Value := EvalE(fP);
end;
function ArcTanHalfReference(aP: Integer): TReal;
const
  // Round(ArcTan(1/2) * 2^4225), generated with Python's Decimal at
  // 1400 decimal digits using the direct alternating series, without reduction.
  hexDigits =
    'ed63382b0dda7b456fe445ecbc3a8d036e141587261cdf00e2cf16e6e9624709' +
    'fa9c5917892b516c87c812f8c6a46182cee1e80efd3c0013d6d85e3686228dbd' +
    '7913475341b29b656ebfea02086ccb075336dd0907697538dfd26c5be1547791' +
    'c1689ec34bd7be5befaeb8b1bfee054d3c36a6b0400bd856f0d36426a3baf6a7' +
    '196cf7ba12c6925e333ec575d9967b05cc47e00763c7bb3b2beed3b88a75fb6a' +
    'be2f2645c8913e64c3ddf33a81c6e1b23957e40f46313b0e2a0b588f9c875376' +
    'b7f9d6d6828e3e8f0ee6e2923889d0ba493bb9721de2d5809c6b61e92b3329d1' +
    'bdc3044455811a9267e2298b3447ed0cf40339dd0b54957a04ef35b342113e3b' +
    '93b9ceb6d527472f25860ecb3ecf9f23c950fdf8a412c0300c2e88b259314d0c' +
    'ce4f48d4b7fb97d100ca90660ca00b8a7e44e68c4b04df22da8ff38f518c1a22' +
    '4a4193bf7b1651fdf2cd895a58333d5584286da04fa09ca4271c23e5f59f28c1' +
    'ab649e1f649730af232c8de18bef78c0a1c60fa2159881867a3f4622a362a873' +
    'fb7c73f4649cf9853a7c776ec7d54459d8a5623c8d135aa61fcdc1aca02a8d25' +
    'e0e98789a1e45edd12a0ebc624726b8f00f2a38a22a3aa604b7d1c91d8771723' +
    '0f5a150a64f380dece05ffc2f42d6f8d0c7f4f18f998760699dad46b02f76596' +
    '595df2fa9a7fb7172ec888154391f22cc1a69b856dd1aa3e052aa50c63a9fc1d' +
    '21a9ff81e9a408a0ad2c4eb1c8ccd570';
var n: TInteger;
begin
  n.Init(hexDigits, 16);
  Result.Init(n, 4224);
  Result := Result.Mul2Exp(-4225).BinaryRoundTo(aP);
end;

function WithinTwoUlps(const aActual, aExpected: TReal): Boolean;
var tol: TReal;
begin
  tol := TReal.One(aExpected.BinDigitCount);
  tol := tol.Mul2Exp(aExpected.Exponent - aExpected.BinDigitCount + 2);
  Result := (aActual - aExpected).Abs <= tol;
end;

function CmplxWithinTwoUlps(const aActual, aExpected: TCmplx): Boolean;
begin
  Result := WithinTwoUlps(aActual.Re, aExpected.Re) and
    WithinTwoUlps(aActual.Im, aExpected.Im);
end;

procedure TBigRealMathTests.CheckRealReference(aFunc: TRealMathFunction;
  const aHex: String; aInput: Double; aScale: Integer);
const precisions: array [0..3] of Integer = (128, 256, 1024, 4096);
var i, p: Integer;
    a, actual, expected: TReal;
begin
  i := 0;
  while i < Length(precisions) do begin
    p := precisions[i];
    if p + 128 > aScale then break;
    a.Init(aInput, p);
    expected := ReferenceReal(aHex, p, aScale);

    actual := aFunc(a);

    CheckEquals(p, actual.BinDigitCount);
    CheckTrue(WithinTwoUlps(actual, expected), IntToStr(p) + ' bits');

    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.CheckCmplxReference(aFunc: TCmplxMathFunction;
  const aReHex, aImHex: String; aScale: Integer);
const precisions: array [0..3] of Integer = (128, 256, 1024, 4096);
var i, p: Integer;
    re, im: TReal;
    z, actual, expected: TCmplx;
begin
  i := 0;
  while i < Length(precisions) do begin
    p := precisions[i];
    if p + 128 > aScale then break;
    re.Init(0.5, p);
    im.Init(0.25, p);
    z.Init(re, im);
    expected.Init(ReferenceReal(aReHex, p, aScale),
      ReferenceReal(aImHex, p, aScale));

    actual := aFunc(z);

    CheckEquals(p, actual.Re.BinDigitCount);
    CheckEquals(p, actual.Im.BinDigitCount);
    CheckTrue(WithinTwoUlps(actual.Re, expected.Re), IntToStr(p) + ' real bits');
    CheckTrue(WithinTwoUlps(actual.Im, expected.Im), IntToStr(p) + ' imaginary bits');

    Inc(i);
  end;
end;

{$region 'TBigRealMathTests'}

procedure TBigRealMathTests.TestCscReference;
begin
  CheckRealReference(RealCsc, cNewCsc, 0.5, 4224);
end;

procedure TBigRealMathTests.TestSecReference;
begin
  CheckRealReference(RealSec, cNewSec, 0.5, 4224);
end;

procedure TBigRealMathTests.TestSinhReference;
begin
  CheckRealReference(RealSinh, cNewSinh, 0.5, 4224);
end;

procedure TBigRealMathTests.TestCoshReference;
begin
  CheckRealReference(RealCosh, cNewCosh, 0.5, 4224);
end;

procedure TBigRealMathTests.TestTanhReference;
begin
  CheckRealReference(RealTanh, cNewTanh, 0.5, 4224);
end;

procedure TBigRealMathTests.TestArcCscReference;
begin
  CheckRealReference(RealArcCsc, cNewArcCsc, 2, 4224);
end;

procedure TBigRealMathTests.TestArcSecReference;
begin
  CheckRealReference(RealArcSec, cNewArcSec, 2, 4224);
end;

procedure TBigRealMathTests.TestAddedFunctionsZero;
var zero, actual: TReal;
begin
  zero := TReal.Zero(128);

  actual := RealSinh(zero);

  CheckTrue(actual.IsZeroQ);
  CheckEquals(128, actual.BinDigitCount);

  actual := RealTanh(zero);

  CheckTrue(actual.IsZeroQ);
  CheckEquals(128, actual.BinDigitCount);

  actual := RealCosh(zero);

  CheckTrue(actual = 1.0);
  CheckEquals(128, actual.BinDigitCount);

  actual := RealSec(zero);

  CheckTrue(actual = 1.0);
  CheckEquals(128, actual.BinDigitCount);
end;

procedure TBigRealMathTests.TestAddedFunctionsDouble;
const functions: array [0..6] of TRealMathFunction =
        (RealCsc, RealSec, RealSinh, RealCosh, RealTanh, RealArcCsc, RealArcSec);
      references: array [0..6] of String =
        (cNewCsc, cNewSec, cNewSinh, cNewCosh, cNewTanh,
         cNewArcCsc, cNewArcSec);
var i: Integer;
    x, actual, expected: TReal;
begin
  i := 0;
  while i < Length(functions) do begin
    if i < 5 then x.Init(0.5, 53) else x.Init(2, 53);
    expected := ReferenceReal(references[i], x.BinDigitCount, 4224);

    actual := functions[i](x);

    CheckEquals(x.BinDigitCount, actual.BinDigitCount);
    CheckTrue(WithinTwoUlps(actual, expected), IntToStr(i));

    Inc(i);
  end;
end;

procedure TBigRealMathTests.TestHyperbolicTiny;
var tiny, actual: TReal;
begin
  tiny := TReal.One(128).Mul2Exp(-2000);

  actual := RealSinh(tiny);

  CheckTrue(WithinTwoUlps(actual, tiny));

  actual := RealTanh(-tiny);

  CheckTrue(WithinTwoUlps(actual, -tiny));

  actual := RealCosh(tiny);

  CheckTrue(actual = 1.0);

  actual := RealCsc(tiny);

  CheckTrue(WithinTwoUlps(actual, tiny.Reciprocal));

  actual := RealSec(tiny);

  CheckTrue(actual = 1.0);
end;

procedure TBigRealMathTests.TestHyperbolicThreshold;
var i: Integer;
    x, delta, e, sh, ch, actual: TReal;
begin
  delta := TReal.One(384).Mul2Exp(-200);
  i := -1;
  while i <= 1 do begin
    x.Init(0.5, 384);
    x := x + i * delta;
    e := RealExp(x);
    sh := (e - e.Reciprocal).Mul2Exp(-1);
    ch := (e + e.Reciprocal).Mul2Exp(-1);
    x := x.BinaryRoundTo(256);

    actual := RealSinh(x);

    CheckTrue(WithinTwoUlps(actual, sh.BinaryRoundTo(256)));

    actual := RealCosh(x);

    CheckTrue(WithinTwoUlps(actual, ch.BinaryRoundTo(256)));

    actual := RealTanh(x);

    CheckTrue(WithinTwoUlps(actual, (sh / ch).BinaryRoundTo(256)));

    Inc(i);
  end;
end;

procedure TBigRealMathTests.TestHyperbolicLarge;
var x, expected, actual: TReal;
begin
  x.Init(1000, 384);
  expected := RealExp(x).Mul2Exp(-1).BinaryRoundTo(128);
  x := x.BinaryRoundTo(128);

  actual := RealSinh(x);

  CheckTrue(WithinTwoUlps(actual, expected));

  actual := RealCosh(-x);

  CheckTrue(WithinTwoUlps(actual, expected));

  actual := RealTanh(x);

  CheckTrue(actual = 1.0);

  x := TReal.One(128).Mul2Exp(2000);

  actual := RealTanh(-x);

  CheckTrue(actual = -1.0);
  CheckEquals(128, actual.BinDigitCount);
end;

procedure TBigRealMathTests.TestAddedFunctionsSymmetry;
const oddFunctions: array [0..3] of TRealMathFunction =
        (RealCsc, RealSinh, RealTanh, RealArcCsc);
      evenFunctions: array [0..1] of TRealMathFunction = (RealSec, RealCosh);
var i: Integer;
    x, positive, negative, expected: TReal;
begin
  x.Init(2, 256);
  i := 0;
  while i < Length(oddFunctions) do begin
    positive := oddFunctions[i](x);
    negative := oddFunctions[i](-x);

    CheckTrue(WithinTwoUlps(negative, -positive));

    Inc(i);
  end;

  i := 0;
  while i < Length(evenFunctions) do begin
    positive := evenFunctions[i](x);
    negative := evenFunctions[i](-x);

    CheckTrue(WithinTwoUlps(negative, positive));

    Inc(i);
  end;

  expected := (EvalPi(384) - RealArcSec(x.BinaryRoundTo(384))).BinaryRoundTo(256);

  negative := RealArcSec(-x);

  CheckTrue(WithinTwoUlps(negative, expected));
end;

procedure TBigRealMathTests.TestReciprocalTrigNearPoles;
var piVal, x, expected, actual: TReal;
begin
  piVal := ReferenceReal(cPiWide, 1280, 4224);
  x := piVal.BinaryRoundTo(256);
  expected := (piVal - x.BinaryRoundTo(1280)).Reciprocal.BinaryRoundTo(256);

  actual := RealCsc(x);

  CheckTrue(WithinTwoUlps(actual, expected));

  piVal := piVal.Mul2Exp(-1);
  x := piVal.BinaryRoundTo(256);
  expected := (piVal - x.BinaryRoundTo(1280)).Reciprocal.BinaryRoundTo(256);

  actual := RealSec(x);

  CheckTrue(WithinTwoUlps(actual, expected));
end;

procedure TBigRealMathTests.TestReciprocalInverseEndpoints;
var one, piVal, halfPi, actual: TReal;
begin
  one := TReal.One(256);
  piVal := ReferenceReal(cPiWide, 256, 4224);
  halfPi := piVal.Mul2Exp(-1);

  actual := RealArcCsc(one);

  CheckTrue(WithinTwoUlps(actual, halfPi));

  actual := RealArcCsc(-one);

  CheckTrue(WithinTwoUlps(actual, -halfPi));

  actual := RealArcSec(one);

  CheckTrue(actual.IsZeroQ);
  CheckEquals(256, actual.BinDigitCount);

  actual := RealArcSec(-one);

  CheckTrue(WithinTwoUlps(actual, piVal));
end;

procedure TBigRealMathTests.TestReciprocalInverseNearEndpoints;
var x, delta, expected, actual: TReal;
begin
  delta := TReal.One(256).Mul2Exp(-200);
  x := TReal.One(256) + delta;
  // arcsec(1+d) = sqrt(2*d) * (1 + O(d)).
  expected := TReal.One(128).Mul2Exp(-100) * RealSqrt(TReal.One(128).Mul2Exp(1));

  actual := RealArcSec(x).BinaryRoundTo(128);

  CheckTrue(WithinTwoUlps(actual, expected));

  expected := RealArcTan(RealSqrt((x.BinaryRoundTo(512) - TInteger(1)) *
    (x.BinaryRoundTo(512) + TInteger(1)))).BinaryRoundTo(256);

  actual := RealArcSec(x);

  CheckTrue(WithinTwoUlps(actual, expected));

  expected := RealArcCos(x.BinaryRoundTo(512).Reciprocal);
  expected := (EvalPi(512).Mul2Exp(-1) - expected).BinaryRoundTo(256);

  actual := RealArcCsc(x);

  CheckTrue(WithinTwoUlps(actual, expected));
end;

procedure TBigRealMathTests.TestReciprocalInverseLarge;
var x, expected, actual: TReal;
begin
  x := TReal.One(128).Mul2Exp(2000);
  expected := x.Reciprocal;

  actual := RealArcCsc(-x);

  CheckTrue(WithinTwoUlps(actual, -expected));

  expected := ReferenceReal(cPiWide, 128, 4224).Mul2Exp(-1);

  actual := RealArcSec(x);

  CheckTrue(WithinTwoUlps(actual, expected));
end;

procedure TBigRealMathTests.TestCscSingularity;
var actual: TReal;
    raised: Boolean;
begin
  raised := False;

  try
    actual := RealCsc(TReal.Zero(128));
  except
    on EDivByZero do raised := True;
  end;

  CheckTrue(raised);
end;

procedure TBigRealMathTests.TestExpDbl;
var a: TReal;
    d: Double;
begin
  a := 1;
  a := RealExp(a);
  d := a.AsDouble;
  CheckEquals(Exp(1), d, 1e-14);

  a := -1;
  a := RealExp(a);
  d := a.AsDouble;
  CheckEquals(Exp(-1), d, 1e-15);

  a := 9;
  a := RealExp(a);
  d := a.AsDouble;
  CheckEquals(Exp(9), d, 1e-11);
end;

procedure TBigRealMathTests.TestExp96;
var a: TReal;
begin
  a.Init(1, 96);
  a := RealExp(a);
{$ifdef Limb64}
  a := a.BinaryRoundTo(96);
  CheckEquals(2, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  CheckEquals($adf85458a2bb4a9a, a.Fraction[1]);
  CheckEquals($afdc562000000000, a.Fraction[0]);
{$else}
  CheckEquals(3, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  // Result is obtained by Mathematica expression
  // BaseForm[2^-2 N[Exp[1], Log10[2] 96], 16]
  CheckEquals($adf85458, a.Fraction[2]);
  CheckEquals($a2bb4a9a, a.Fraction[1]);
  CheckEquals($afdc5620, a.Fraction[0]);
{$endif}
end;

procedure TBigRealMathTests.TestExp128;
var a: TReal;
begin
  a.Init(1, 128);
  a := RealExp(a);
{$ifdef Limb64}
  CheckEquals(2, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  CheckEquals($adf85458a2bb4a9a, a.Fraction[1]);
  CheckEquals($afdc5620273d3cf2, a.Fraction[0]);
{$else}
  CheckEquals(4, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  // Result is obtained by Mathematica expression
  // BaseForm[2^-2 N[Exp[1], Log10[2] 128], 16]
  CheckEquals($adf85458, a.Fraction[3]);
  CheckEquals($a2bb4a9a, a.Fraction[2]);
  CheckEquals($afdc5620, a.Fraction[1]);
  CheckEquals($273d3cf2, a.Fraction[0]);
{$endif}
end;

procedure TBigRealMathTests.TestExp160;
var a: TReal;
begin
  a.Init(1, 160);
  a := RealExp(a);
{$ifdef Limb64}
  a := a.BinaryRoundTo(160);
  CheckEquals(3, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  CheckEquals($adf85458a2bb4a9a, a.Fraction[2]);
  CheckEquals($afdc5620273d3cf1, a.Fraction[1]);
  CheckEquals($d8b9c58400000000, a.Fraction[0]);
{$else}
  CheckEquals(5, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  // Result is obtained by Mathematica expression
  // BaseForm[2^-2 N[Exp[1], Log10[2] 160], 16]
  CheckEquals($adf85458, a.Fraction[4]);
  CheckEquals($a2bb4a9a, a.Fraction[3]);
  CheckEquals($afdc5620, a.Fraction[2]);
  CheckEquals($273d3cf1, a.Fraction[1]);
  CheckEquals($d8b9c584, a.Fraction[0]);
{$endif}
end;

procedure TBigRealMathTests.TestExp192;
var a: TReal;
begin
  a.Init(1, 192);
  a := RealExp(a);
{$ifdef Limb64}
  CheckEquals(3, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  CheckEquals($adf85458a2bb4a9a, a.Fraction[2]);
  CheckEquals($afdc5620273d3cf1, a.Fraction[1]);
  CheckEquals($d8b9c583ce2d3696, a.Fraction[0]);
{$else}
  CheckEquals(6, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  // Result is obtained by Mathematica expression
  // BaseForm[2^-2 N[Exp[1], Log10[2] 192], 16]
  CheckEquals($adf85458, a.Fraction[5]);
  CheckEquals($a2bb4a9a, a.Fraction[4]);
  CheckEquals($afdc5620, a.Fraction[3]);
  CheckEquals($273d3cf1, a.Fraction[2]);
  CheckEquals($d8b9c583, a.Fraction[1]);
  CheckEquals($ce2d3696, a.Fraction[0]);
{$endif}
end;

procedure TBigRealMathTests.TestExp256;
var a: TReal;
begin
  a.Init(1, 256);
  a := RealExp(a);
{$ifdef Limb64}
  CheckEquals(4, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  CheckEquals($adf85458a2bb4a9a, a.Fraction[3]);
  CheckEquals($afdc5620273d3cf1, a.Fraction[2]);
  CheckEquals($d8b9c583ce2d3695, a.Fraction[1]);
  CheckEquals($a9e13641146433fc, a.Fraction[0]);
{$else}
  CheckEquals(8, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  // Result is obtained by Mathematica expression
  // BaseForm[2^-2 N[Exp[1], Log10[2] 256], 16]
  CheckEquals($adf85458, a.Fraction[7]);
  CheckEquals($a2bb4a9a, a.Fraction[6]);
  CheckEquals($afdc5620, a.Fraction[5]);
  CheckEquals($273d3cf1, a.Fraction[4]);
  CheckEquals($d8b9c583, a.Fraction[3]);
  CheckEquals($ce2d3695, a.Fraction[2]);
  CheckEquals($a9e13641, a.Fraction[1]);
  CheckEquals($146433fc, a.Fraction[0]);
{$endif}
end;

procedure TBigRealMathTests.TestExp512;
var a: TReal;
    f: TArray<UInt64>;
begin
  a.Init(1, 512);
  a := RealExp(a);

  f := GetFraction(a);
  CheckEquals(8, Length(f));
  CheckEquals(1, a.Exponent);
  // Result is obtained by Mathematica expression
  // BaseForm[2^-2 N[Exp[1], Log10[2] 512], 16]
  CheckEquals($adf85458a2bb4a9a, f[7]);
  CheckEquals($afdc5620273d3cf1, f[6]);
  CheckEquals($d8b9c583ce2d3695, f[5]);
  CheckEquals($a9e13641146433fb, f[4]);
  CheckEquals($cc939dce249b3ef9, f[3]);
  CheckEquals($7d2fe363630c75d8, f[2]);
  CheckEquals($f681b202aec4617a, f[1]);
  CheckEquals($d3df1ed5d5fd6561, f[0]);
end;

procedure TBigRealMathTests.TestExp1024;
var a: TReal;
    f: TArray<UInt64>;
begin
  a.Init(1, 1024);
  a := RealExp(a);

  f := GetFraction(a);
  CheckEquals(16, Length(f));
  CheckEquals(1, a.Exponent);
  // Result is obtained by Mathematica expression
  // BaseForm[2^-2 N[Exp[1], Log10[2] 1024, 16]
  CheckEquals($adf85458a2bb4a9a, f[15]);
  CheckEquals($afdc5620273d3cf1, f[14]);
  CheckEquals($d8b9c583ce2d3695, f[13]);
  CheckEquals($a9e13641146433fb, f[12]);
  CheckEquals($cc939dce249b3ef9, f[11]);
  CheckEquals($7d2fe363630c75d8, f[10]);
  CheckEquals($f681b202aec4617a, f[9]);
  CheckEquals($d3df1ed5d5fd6561, f[8]);
  CheckEquals($2433f51f5f066ed0, f[7]);
  CheckEquals($856365553ded1af3, f[6]);
  CheckEquals($b557135e7f57c935, f[5]);
  CheckEquals($984f0c70e0e68b77, f[4]);
  CheckEquals($e2a689daf3efe872, f[3]);
  CheckEquals($1df158a136ade735, f[2]);
  CheckEquals($30acca4f483a797a, f[1]);
  CheckEquals($bc0ab182b324fb62, f[0]);
end;

procedure TBigRealMathTests.TestExp4096;
var a: TReal;
    f: TArray<UInt64>;
begin
  a.Init(1, 4096);
  a := RealExp(a);

  f := GetFraction(a);
  CheckEquals(64, Length(f));
  CheckEquals($adf85458a2bb4a9a, f[63]);
  CheckEquals($afdc5620273d3cf1, f[62]);
  CheckEquals($d8b9c583ce2d3695, f[61]);
  CheckEquals($a9e13641146433fb, f[60]);
  CheckEquals($cc939dce249b3ef9, f[59]);
  CheckEquals($7d2fe363630c75d8, f[58]);
  CheckEquals($f681b202aec4617a, f[57]);
  CheckEquals($d3df1ed5d5fd6561, f[56]);
  CheckEquals($2433f51f5f066ed0, f[55]);
  CheckEquals($856365553ded1af3, f[54]);
  CheckEquals($b557135e7f57c935, f[53]);
  CheckEquals($984f0c70e0e68b77, f[52]);
  CheckEquals($e2a689daf3efe872, f[51]);
  CheckEquals($1df158a136ade735, f[50]);
  CheckEquals($30acca4f483a797a, f[49]);
  CheckEquals($bc0ab182b324fb61, f[48]);
  CheckEquals($d108a94bb2c8e3fb, f[47]);
  CheckEquals($b96adab760d7f468, f[46]);
  CheckEquals($1d4f42a3de394df4, f[45]);
  CheckEquals($ae56ede76372bb19, f[44]);
  CheckEquals($0b07a7c8ee0a6d70, f[43]);
  CheckEquals($9e02fce1cdf7e2ec, f[42]);
  CheckEquals($c03404cd28342f61, f[41]);
  CheckEquals($9172fe9ce98583ff, f[40]);
  CheckEquals($8e4f1232eef28183, f[39]);
  CheckEquals($c3fe3b1b4c6fad73, f[38]);
  CheckEquals($3bb5fcbc2ec22005, f[37]);
  CheckEquals($c58ef1837d1683b2, f[36]);
  CheckEquals($c6f34a26c1b2effa, f[35]);
  CheckEquals($886b4238611fcfdc, f[34]);
  CheckEquals($de355b3b6519035b, f[33]);
  CheckEquals($bc34f4def99c0238, f[32]);
  CheckEquals($61b46fc9d6e6c907, f[31]);
  CheckEquals($7ad91d2691f7f7ee, f[30]);
  CheckEquals($598cb0fac186d91c, f[29]);
  CheckEquals($aefe130985139270, f[28]);
  CheckEquals($b4130c93bc437944, f[27]);
  CheckEquals($f4fd4452e2d74dd3, f[26]);
  CheckEquals($64f2e21e71f54bff, f[25]);
  CheckEquals($5cae82ab9c9df69e, f[24]);
  CheckEquals($e86d2bc522363a0d, f[23]);
  CheckEquals($abc521979b0deada, f[22]);
  CheckEquals($1dbf9a42d5c4484e, f[21]);
  CheckEquals($0abcd06bfa53ddef, f[20]);
  CheckEquals($3c1b20ee3fd59d7c, f[19]);
  CheckEquals($25e41d2b669e1ef1, f[18]);
  CheckEquals($6e6f52c3164df4fb, f[17]);
  CheckEquals($7930e9e4e58857b6, f[16]);
  CheckEquals($ac7d5f42d69f6d18, f[15]);
  CheckEquals($7763cf1d55034004, f[14]);
  CheckEquals($87f55ba57e31cc7a, f[13]);
  CheckEquals($7135c886efb4318a, f[12]);
  CheckEquals($ed6a1e012d9e6832, f[11]);
  CheckEquals($a907600a918130c4, f[10]);
  CheckEquals($6dc778f971ad0038, f[9]);
  CheckEquals($092999a333cb8b7a, f[8]);
  CheckEquals($1a1db93d7140003c, f[7]);
  CheckEquals($2a4ecea9f98d0acc, f[6]);
  CheckEquals($0a8291cdcec97dcf, f[5]);
  CheckEquals($8ec9b55a7f88a46b, f[4]);
  CheckEquals($4db5a851f44182e1, f[3]);
  CheckEquals($c68a007e5e0dd902, f[2]);
  CheckEquals($0bfd64b645036c7a, f[1]);
  CheckEquals($4e677d2c38532a3a, f[0]);
end;

procedure TBigRealMathTests.TestExpIntZero;
var a: TReal;
begin
  a := RealExp(0, 128);

  CheckTrue(a = 1.0);
  CheckEquals(128, a.BinDigitCount);
end;

procedure TBigRealMathTests.TestExpIntPositive128;
var a: TReal;
    f: TArray<UInt64>;
begin
  a := RealExp(2, 128);

  f := GetFraction(a);
  CheckEquals(128, a.BinDigitCount);
  CheckEquals(2, a.Exponent);
  CheckEquals(1, a.Signum);
  CheckEquals($ec7325c6a6ed6e61, f[1]);
  CheckEquals($9d1dd1035b455dd4, f[0]);
end;

procedure TBigRealMathTests.TestExpIntNegative128;
var a: TReal;
    f: TArray<UInt64>;
begin
  a := RealExp(-1, 128);

  f := GetFraction(a);
  CheckEquals(128, a.BinDigitCount);
  CheckEquals(-2, a.Exponent);
  CheckEquals(1, a.Signum);
  CheckEquals($bc5ab1b16779be35, f[1]);
  CheckEquals($75bd8f0520a9f21c, f[0]);
end;

procedure TBigRealMathTests.TestExpIntPrecision;
const precisions: array [0..5] of Integer = (1, 53, 96, 192, 512, 4096);
var a, expected: TReal;
    i, p: Integer;
begin
  i := 0;
  while i < Length(precisions) do begin
    p := precisions[i];
    expected := RealExp(TReal.One(p + 128)).BinaryRoundTo(p);

    a := RealExp(1, p);

    CheckEquals(expected.BinDigitCount, a.BinDigitCount);
    CheckTrue(a = expected);

    Inc(i);
  end;
end;

procedure TBigRealMathTests.TestExpIntLarge;
const args: array [0..5] of Integer = (9, -9, 1000, -1000, 1000000000, -1000000000);
var a, x, expected: TReal;
    i: Integer;
begin
  i := 0;
  while i < Length(args) do begin
    x.Init(args[i], 256);
    expected := RealExp(x).BinaryRoundTo(128);

    a := RealExp(args[i], 128);

    CheckEquals(128, a.BinDigitCount);
    CheckTrue(a = expected);

    Inc(i);
  end;
end;

procedure TBigRealMathTests.TestLn128;
var a: TReal;
begin
  a.InitRational(3, 2, 128);
  a := RealLn(a);
{$ifdef Limb64}
  CheckEquals(2, Length(a.Fraction));
  CheckEquals(-2, a.Exponent);
  CheckEquals($cf991f65fcc25f95, a.Fraction[1]);
  CheckEquals($b46bb37a02910c0d, a.Fraction[0]);
{$else}
  CheckEquals(4, Length(a.Fraction));
  CheckEquals(-2, a.Exponent);
  // Result is obtained by Mathematica expression
  // BaseForm[2 N[Log[3/2], Log10[2] 128], 16]
  CheckEquals($cf991f65, a.Fraction[3]);
  CheckEquals($fcc25f95, a.Fraction[2]);
  CheckEquals($b46bb37a, a.Fraction[1]);
  CheckEquals($02910c0d, a.Fraction[0]);
{$endif}
end;

procedure TBigRealMathTests.TestExp;
var a: TReal;
    f: TArray<UInt64>;
begin
  a.Init(0.22314355131421, 128); // a := Log(1.25); (* with 53 bits precision *)
  a := RealExp(a);
  CheckEquals(1.25, a.AsDouble, 1e-15);

  a.Init(2, 128);
  a := RealExp(a);
  f := GetFraction(a);

  CheckEquals(2, Length(f));
  CheckEquals($ec7325c6a6ed6e61, f[1]);
  CheckEquals($9d1dd1035b455dd4, f[0]);
end;

procedure TBigRealMathTests.TestLn;
var a: TReal;
begin
  /// BaseForm[N[1/4 Log[10], Log10[2] 128], 16]
  a.Init(10, 128);
  a := RealLn(a);
{$ifdef Limb64}
  CheckEquals(2, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  CheckEquals($935d8dddaaa8ac16, a.Fraction[1]);
  CheckEquals($ea56d62b82d30a29, a.Fraction[0]);
{$else}
  CheckEquals(4, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  CheckEquals($935d8ddd, a.Fraction[3]);
  CheckEquals($aaa8ac16, a.Fraction[2]);
  CheckEquals($ea56d62b, a.Fraction[1]);
  CheckEquals($82d30a29, a.Fraction[0]);
{$endif}

  /// BaseForm[N[Log[1/2], Log10[2] 128], 16]
  a.Init(0.5, 128);
  a := RealLn(a);
{$ifdef Limb64}
  CheckEquals(2, Length(a.Fraction));
  CheckEquals($b17217f7d1cf79ab, a.Fraction[1]);
  CheckEquals($c9e3b39803f2f6af, a.Fraction[0]);
{$else}
  CheckEquals(4, Length(a.Fraction));
  CheckEquals($b17217f7, a.Fraction[3]);
  CheckEquals($d1cf79ab, a.Fraction[2]);
  CheckEquals($c9e3b398, a.Fraction[1]);
  CheckEquals($03f2f6af, a.Fraction[0]);
{$endif}
end;

procedure TBigRealMathTests.TestLog10;
var a: TReal;
begin
  /// BaseForm[N[2 Log10[2], Log10[2] 128], 16]
  a.Init(2, 128);
  a := RealLog10(a);
{$ifdef Limb64}
  CheckEquals(2, Length(a.Fraction));
  CheckEquals(-2, a.Exponent);
  CheckEquals($9a209a84fbcff798, a.Fraction[1]);
  CheckEquals($8f8959ac0b7c9178, a.Fraction[0]);
{$else}
  CheckEquals(4, Length(a.Fraction));
  CheckEquals(-2, a.Exponent);
  CheckEquals($9a209a84, a.Fraction[3]);
  CheckEquals($fbcff798, a.Fraction[2]);
  CheckEquals($8f8959ac, a.Fraction[1]);
  CheckEquals($0b7c9178, a.Fraction[0]);
{$endif}

  a.InitRational(1, 256, 128);
  a := RealLog10(a);
{$ifdef Limb64}
  CheckEquals(2, Length(a.Fraction));
  CheckEquals(-1, a.Signum);
  CheckEquals(1, a.Exponent);
  CheckEquals($9a209a84fbcff798, a.Fraction[1]);
  CheckEquals($8f8959ac0b7c9178, a.Fraction[0]);
{$else}
  CheckEquals(4, Length(a.Fraction));
  CheckEquals(-1, a.Signum);
  CheckEquals(1, a.Exponent);
  CheckEquals($9a209a84, a.Fraction[3]);
  CheckEquals($fbcff798, a.Fraction[2]);
  CheckEquals($8f8959ac, a.Fraction[1]);
  CheckEquals($0b7c9178, a.Fraction[0]);
{$endif}
end;

procedure TBigRealMathTests.TestPiDbl;
var a: TReal;
    d: Double;
begin
  a := EvalPi(53);

  d := Pi;
  CheckEquals(d, a.AsDouble, 0);
end;

procedure TBigRealMathTests.TestPi128;
var a: TReal;
begin
  a := EvalPi(128);

{$ifdef Limb64}
  CheckEquals(2, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  // round(Pi * 2^126)
  CheckEquals($c90fdaa22168c234, a.Fraction[1]);
  CheckEquals($c4c6628b80dc1cd1, a.Fraction[0]);
{$else}
  CheckEquals(4, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  // round(Pi * 2^126)
  CheckEquals($c90fdaa2, a.Fraction[3]);
  CheckEquals($2168c234, a.Fraction[2]);
  CheckEquals($c4c6628b, a.Fraction[1]);
  CheckEquals($80dc1cd1, a.Fraction[0]);
{$endif}
end;

procedure TBigRealMathTests.TestPi256;
var a: TReal;
begin
  a := EvalPi(256);

{$ifdef Limb64}
  CheckEquals(4, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  // round(Pi * 2^254)
  CheckEquals($c90fdaa22168c234, a.Fraction[3]);
  CheckEquals($c4c6628b80dc1cd1, a.Fraction[2]);
  CheckEquals($29024e088a67cc74, a.Fraction[1]);
  CheckEquals($020bbea63b139b22, a.Fraction[0]);
{$else}
  CheckEquals(8, Length(a.Fraction));
  CheckEquals(1, a.Exponent);
  // round(Pi * 2^254)
  CheckEquals($c90fdaa2, a.Fraction[7]);
  CheckEquals($2168c234, a.Fraction[6]);
  CheckEquals($c4c6628b, a.Fraction[5]);
  CheckEquals($80dc1cd1, a.Fraction[4]);
  CheckEquals($29024e08, a.Fraction[3]);
  CheckEquals($8a67cc74, a.Fraction[2]);
  CheckEquals($020bbea6, a.Fraction[1]);
  CheckEquals($3b139b22, a.Fraction[0]);
{$endif}
end;

procedure TBigRealMathTests.TestExpThreeQuarters1024;
var x, actual, expected: TReal;
begin
  x.Init(0.75, 1024);
  expected := ReferenceReal(cExpThreeQuarters, 1024);

  actual := RealExp(x);

  CheckTrue(WithinTwoUlps(actual, expected));
end;

procedure TBigRealMathTests.TestSqrtNearPowerOfTwo;
var one, x, actual, expected: TReal;
begin
  one := TReal.One(512);
  x := one - one.Mul2Exp(-129);
  expected := x.BinaryRoundTo(256);
  x := x * x;

  actual := RealSqrt(x.BinaryRoundTo(256));

  CheckTrue(WithinTwoUlps(actual, expected));
end;

procedure TBigRealMathTests.TestECachePrecision;
const precisions: array [0..11] of Integer =
        (1, 32, 53, 54, 65, 129, 513, 95, 257, 128, 1024, 64);
var i, p: Integer;
    actual, expected: TReal;
begin
  i := 0;
  while i < Length(precisions) do begin
    p := precisions[i];
    expected := RealExp(TReal.One(p + 128)).BinaryRoundTo(p);

    actual := EvalE(p);

    CheckEquals(expected.BinDigitCount, actual.BinDigitCount);
    CheckTrue(actual = expected, IntToStr(p) + ' bits');

    Inc(i);
  end;
end;

procedure TBigRealMathTests.TestECacheIndependence;
var a, retained, actual, expected: TReal;
    fraction: TLimbArray;
begin
  expected := RealExp(TReal.One(512)).BinaryRoundTo(256);
  retained := EvalE(256);
  a := EvalE(256);
  fraction := a.Fraction;

  fraction[0] := 0;
  actual := EvalE(256);

  CheckTrue(retained = expected);
  CheckTrue(actual = expected);

  a := EvalE(8192);
  actual := EvalE(256);

  CheckEquals(8192, a.BinDigitCount);
  CheckTrue(retained = expected);
  CheckTrue(actual = expected);
end;

procedure TBigRealMathTests.TestECacheConcurrent;
var threads: TArray<TEEvaluationThread>;
    i, p: Integer;
    expected: TReal;
begin
  SetLength(threads, 4);
  try
    i := 0;
    while i < Length(threads) do begin
      threads[i] := TEEvaluationThread.Create(1024 * (i + 1));
      threads[i].Start;
      Inc(i);
    end;

    i := 0;
    while i < Length(threads) do begin
      threads[i].WaitFor;
      p := 1024 * (i + 1);
      expected := RealExp(TReal.One(p + 128)).BinaryRoundTo(p);

      CheckTrue(threads[i].FatalException = nil);
      CheckEquals(p, threads[i].Value.BinDigitCount);
      CheckTrue(threads[i].Value = expected);

      Inc(i);
    end;
  finally
    i := 0;
    while i < Length(threads) do begin
      threads[i].Free;
      Inc(i);
    end;
  end;
end;
procedure TBigRealMathTests.TestPiCachePrecision;
const precisions: array [0..6] of Integer = (129, 65, 513, 95, 257, 128, 1024);
var i, p: Integer;
    actual, expected: TReal;
begin
  i := 0;
  while i < Length(precisions) do begin
    p := precisions[i];
    expected := ReferenceReal(cPiWide, p, 4224);

    actual := EvalPi(p);

    CheckEquals(expected.BinDigitCount, actual.BinDigitCount);
    CheckTrue(actual = expected);

    Inc(i);
  end;
end;

procedure TBigRealMathTests.TestPiCacheIndependence;
var a, retained, actual, expected: TReal;
    fraction: TLimbArray;
begin
  expected := ReferenceReal(cPiWide, 256, 4224);
  retained := EvalPi(256);
  a := EvalPi(256);
  fraction := a.Fraction;

  fraction[0] := 0;
  a := EvalPi(8192);
  actual := EvalPi(256);

  CheckTrue(retained = expected);
  CheckTrue(actual = expected);
  CheckEquals(8192, a.BinDigitCount);
end;

procedure TBigRealMathTests.TestPiCacheConcurrent;
var threads: TArray<TPiEvaluationThread>;
    i, p: Integer;
    expected: TReal;
begin
  SetLength(threads, 4);
  try
    i := 0;
    while i < Length(threads) do begin
      threads[i] := TPiEvaluationThread.Create(1024 * (i + 1));
      threads[i].Start;
      Inc(i);
    end;

    i := 0;
    while i < Length(threads) do begin
      threads[i].WaitFor;
      p := 1024 * (i + 1);
      expected := ReferenceReal(cPiWide, p, 4224);

      CheckTrue(threads[i].FatalException = nil);
      CheckEquals(p, threads[i].Value.BinDigitCount);
      CheckTrue(WithinTwoUlps(threads[i].Value, expected));

      Inc(i);
    end;
  finally
    i := 0;
    while i < Length(threads) do begin
      threads[i].Free;
      Inc(i);
    end;
  end;
end;

procedure TBigRealMathTests.TestTanReference;
begin
  CheckRealReference(RealTan, cTanHalf);
end;

procedure TBigRealMathTests.TestCotReference;
begin
  CheckRealReference(RealCot, cCotHalf);
end;

procedure TBigRealMathTests.TestArcSinReference;
begin
  CheckRealReference(RealArcSin, cArcSinHalf);
end;

procedure TBigRealMathTests.TestArcCosReference;
begin
  CheckRealReference(RealArcCos, cArcCosHalf);
end;

procedure TBigRealMathTests.TestArcCotReference;
begin
  CheckRealReference(RealArcCot, cArcCotHalf);
end;

procedure TBigRealMathTests.TestTan4096;
var a, actual, expected: TReal;
begin
  a.Init(0.5, 4096);
  expected := ReferenceReal(cTanHalfWide, 4096, 4224);

  actual := RealTan(a);

  CheckEquals(4096, actual.BinDigitCount);
  CheckTrue(WithinTwoUlps(actual, expected));
end;

procedure TBigRealMathTests.TestTrigZero;
var z, actual, halfPi: TReal;
begin
  z := TReal.Zero(256);
  halfPi := ReferenceReal(cPiWide, 320, 4224).Mul2Exp(-1).BinaryRoundTo(256);

  actual := RealTan(z);

  CheckTrue(actual.IsZeroQ);
  CheckEquals(256, actual.BinDigitCount);

  actual := RealArcSin(z);

  CheckTrue(actual.IsZeroQ);
  CheckEquals(256, actual.BinDigitCount);

  actual := RealArcCos(z);

  CheckTrue(WithinTwoUlps(actual, halfPi));
  CheckEquals(256, actual.BinDigitCount);

  actual := RealArcCot(z);

  CheckTrue(WithinTwoUlps(actual, halfPi));
  CheckEquals(256, actual.BinDigitCount);
end;

procedure TBigRealMathTests.TestInverseEndpoints;
var one, piVal, halfPi, actual: TReal;
begin
  one := TReal.One(256);
  piVal := ReferenceReal(cPiWide, 256, 4224);
  halfPi := piVal.Mul2Exp(-1);

  actual := RealArcSin(one);

  CheckTrue(WithinTwoUlps(actual, halfPi));

  actual := RealArcSin(-one);

  CheckTrue(WithinTwoUlps(actual, -halfPi));

  actual := RealArcCos(one);

  CheckTrue(actual.IsZeroQ);
  CheckEquals(256, actual.BinDigitCount);

  actual := RealArcCos(-one);

  CheckTrue(WithinTwoUlps(actual, piVal));

  actual := RealArcCot(-one);

  CheckTrue(WithinTwoUlps(actual, -halfPi.Mul2Exp(-1)));
end;

procedure TBigRealMathTests.TestInverseNearEndpoints;
const precisions: array [0..2] of Integer = (128, 256, 1024);
var i, p, pw: Integer;
    one, delta, x, expected, actual, piVal: TReal;
begin
  i := 0;
  while i < Length(precisions) do begin
    p := precisions[i];
    pw := p + 128;
    one := TReal.One(pw);
    delta := one.Mul2Exp(1 - p);
    x := (one - delta).BinaryRoundTo(p);
    // acos(1-d) = sqrt(2*d) * (1 + d/12 + O(d*d)).
    expected := RealSqrt(delta.Mul2Exp(1)) * (one + delta / 12);

    actual := RealArcCos(x);

    CheckEquals(p, actual.BinDigitCount);
    CheckTrue(WithinTwoUlps(actual, expected.BinaryRoundTo(p)));

    piVal := ReferenceReal(cPiWide, pw, 4224);
    actual := RealArcCos(-x);

    CheckTrue(WithinTwoUlps(actual, (piVal - expected).BinaryRoundTo(p)));

    actual := RealArcSin(x);

    CheckTrue(WithinTwoUlps(actual,
      (piVal.Mul2Exp(-1) - expected).BinaryRoundTo(p)));

    Inc(i);
  end;
end;

procedure TBigRealMathTests.TestRealTrigTiny;
var x, actual, expected: TReal;
begin
  x := TReal.One(128).Mul2Exp(-2000);

  actual := RealTan(x);

  CheckTrue(actual = x);

  actual := RealCot(x);

  CheckTrue(actual = x.Reciprocal);

  actual := RealArcSin(x);

  CheckTrue(actual = x);

  actual := RealArcCot(x.Reciprocal);

  CheckTrue(actual = x);

  x := TReal.One(4224).Mul2Exp(-2000);
  expected := (x + x * x * x / 3).BinaryRoundTo(4096);

  actual := RealTan(x.BinaryRoundTo(4096));

  CheckTrue(actual <> x);
  CheckTrue(WithinTwoUlps(actual, expected));
end;

procedure TBigRealMathTests.TestRealTrigSymmetry;
const functions: array [0..3] of TRealMathFunction =
        (RealTan, RealCot, RealArcSin, RealArcCot);
var i: Integer;
    x, pos, neg, piVal: TReal;
begin
  x.Init(0.5, 256);
  i := 0;
  while i < Length(functions) do begin
    pos := functions[i](x);
    neg := functions[i](-x);

    CheckTrue(WithinTwoUlps(neg, -pos));

    Inc(i);
  end;

  piVal := ReferenceReal(cPiWide, 320, 4224);
  pos := RealArcCos(x);
  neg := RealArcCos(-x);

  CheckTrue(WithinTwoUlps(neg, (piVal - pos).BinaryRoundTo(256)));
end;

procedure TBigRealMathTests.TestTanCotNearPoles;
var i: Integer;
    one, x, step, delta, expected, actual, halfPi: TReal;
begin
  one := TReal.One(1280);
  halfPi := ReferenceReal(cPiWide, 1280, 4224).Mul2Exp(-1);
  step := one.Mul2Exp(-254);
  i := 0;
  while i < 2 do begin
    if i = 0 then
      x := (halfPi - step).BinaryRoundTo(256)
    else
      x := (halfPi + step).BinaryRoundTo(256);
    delta := halfPi - x.BinaryRoundTo(1280);
    expected := (one / delta - delta / 3).BinaryRoundTo(256);

    actual := RealTan(x);

    CheckEquals(256, actual.BinDigitCount);
    CheckTrue(WithinTwoUlps(actual, expected));

    expected := (delta + delta * delta * delta / 3).BinaryRoundTo(256);

    actual := RealCot(x);

    CheckTrue(WithinTwoUlps(actual, expected));

    Inc(i);
  end;
end;

procedure TBigRealMathTests.TestTanCotLarge;
var x, actual, expected: TReal;
begin
  x := TReal.One(256).Mul2Exp(2000);
  expected := ReferenceReal(cTanLarge, 256);

  actual := RealTan(x);

  CheckTrue(WithinTwoUlps(actual, expected));

  actual := RealCot(x);

  CheckTrue(WithinTwoUlps(actual, expected.Reciprocal));
end;

procedure TBigRealMathTests.TestTrigSingularities;
var actual: TReal;
    raised: Boolean;
begin
  raised := False;

  try
    actual := RealCot(TReal.Zero(128));
  except
    on EDivByZero do raised := True;
  end;

  CheckTrue(raised);
end;

procedure TBigRealMathTests.TestSinCosDbl;
var a, s, c: TReal;
    ds, dc: Double;
begin
  a.Init(0.5, 53);
  s := RealSin(a);
  c := RealCos(a);

  ds := Sin(0.5);
  dc := Cos(0.5);
  CheckEquals(ds, s.AsDouble, 0);
  CheckEquals(dc, c.AsDouble, 0);

  a.Init(2, 53);
  s := RealSin(a);
  c := RealCos(a);

  ds := 0.9092974268256816953960;
  dc := -0.4161468365471423869976;
  CheckEquals(ds, s.AsDouble, 0);
  CheckEquals(dc, c.AsDouble, 0);
end;

procedure TBigRealMathTests.TestSinCosHalf128;
var a, s, c: TReal;
begin
  a.Init(0.5, 128);
  s := RealSin(a);
  c := RealCos(a);

{$ifdef Limb64}
  CheckEquals(2, Length(s.Fraction));
  CheckEquals(-2, s.Exponent);
  CheckEquals(1, s.Signum);
  CheckEquals($f57743a2582f7f43, s.Fraction[1]);
  CheckEquals($b25e1b27ec1bdb33, s.Fraction[0]);
  CheckEquals(2, Length(c.Fraction));
  CheckEquals(-1, c.Exponent);
  CheckEquals(1, c.Signum);
  CheckEquals($e0a94032dbea7ced, c.Fraction[1]);
  CheckEquals($bddd9da2fafad985, c.Fraction[0]);
{$else}
  CheckEquals(4, Length(s.Fraction));
  CheckEquals(-2, s.Exponent);
  CheckEquals(1, s.Signum);
  CheckEquals($f57743a2, s.Fraction[3]);
  CheckEquals($582f7f43, s.Fraction[2]);
  CheckEquals($b25e1b27, s.Fraction[1]);
  CheckEquals($ec1bdb33, s.Fraction[0]);
  CheckEquals(4, Length(c.Fraction));
  CheckEquals(-1, c.Exponent);
  CheckEquals(1, c.Signum);
  CheckEquals($e0a94032, c.Fraction[3]);
  CheckEquals($dbea7ced, c.Fraction[2]);
  CheckEquals($bddd9da2, c.Fraction[1]);
  CheckEquals($fafad985, c.Fraction[0]);
{$endif}
end;

procedure TBigRealMathTests.TestSinCosTwo128;
var a, s, c: TReal;
begin
  a.Init(2, 128);
  s := RealSin(a);
  c := RealCos(a);

{$ifdef Limb64}
  CheckEquals(2, Length(s.Fraction));
  CheckEquals(-1, s.Exponent);
  CheckEquals(1, s.Signum);
  CheckEquals($e8c7b7568da22efd, s.Fraction[1]);
  CheckEquals($5c240c4004e4ddcb, s.Fraction[0]);
  CheckEquals(2, Length(c.Fraction));
  CheckEquals(-2, c.Exponent);
  CheckEquals(-1, c.Signum);
  CheckEquals($d51132ba9b902521, c.Fraction[1]);
  CheckEquals($997c565db9586bb4, c.Fraction[0]);
{$else}
  CheckEquals(4, Length(s.Fraction));
  CheckEquals(-1, s.Exponent);
  CheckEquals(1, s.Signum);
  CheckEquals($e8c7b756, s.Fraction[3]);
  CheckEquals($8da22efd, s.Fraction[2]);
  CheckEquals($5c240c40, s.Fraction[1]);
  CheckEquals($04e4ddcb, s.Fraction[0]);
  CheckEquals(4, Length(c.Fraction));
  CheckEquals(-2, c.Exponent);
  CheckEquals(-1, c.Signum);
  CheckEquals($d51132ba, c.Fraction[3]);
  CheckEquals($9b902521, c.Fraction[2]);
  CheckEquals($997c565d, c.Fraction[1]);
  CheckEquals($b9586bb4, c.Fraction[0]);
{$endif}
end;

procedure TBigRealMathTests.TestSinCosLarge128;
var a, s, c: TReal;
begin
  a.Init(1048576.5, 128);
  s := RealSin(a);
  c := RealCos(a);

{$ifdef Limb64}
  CheckEquals(2, Length(s.Fraction));
  CheckEquals(-1, s.Exponent);
  CheckEquals(1, s.Signum);
  CheckEquals($be15d8ebe0492119, s.Fraction[1]);
  CheckEquals($0e4a55dc75e7cf34, s.Fraction[0]);
  CheckEquals(2, Length(c.Fraction));
  CheckEquals(-1, c.Exponent);
  CheckEquals(1, c.Signum);
  CheckEquals($ab798416c7c52d60, c.Fraction[1]);
  CheckEquals($bfa5ac42decbd9fb, c.Fraction[0]);
{$else}
  CheckEquals(4, Length(s.Fraction));
  CheckEquals(-1, s.Exponent);
  CheckEquals(1, s.Signum);
  CheckEquals($be15d8eb, s.Fraction[3]);
  CheckEquals($e0492119, s.Fraction[2]);
  CheckEquals($0e4a55dc, s.Fraction[1]);
  CheckEquals($75e7cf34, s.Fraction[0]);
  CheckEquals(4, Length(c.Fraction));
  CheckEquals(-1, c.Exponent);
  CheckEquals(1, c.Signum);
  CheckEquals($ab798416, c.Fraction[3]);
  CheckEquals($c7c52d60, c.Fraction[2]);
  CheckEquals($bfa5ac42, c.Fraction[1]);
  CheckEquals($decbd9fb, c.Fraction[0]);
{$endif}
end;

procedure TBigRealMathTests.TestRealSinCosZero;
var a, s, c: TReal;
begin
  a := TReal.Zero(128);

  RealSinCos(a, s, c);

  CheckTrue(s.IsZeroQ);
  CheckTrue(c = 1.0);
  CheckEquals(a.BinDigitCount, s.BinDigitCount);
  CheckEquals(a.BinDigitCount, c.BinDigitCount);
end;

procedure TBigRealMathTests.TestRealSinCosDbl;
var a, s, c: TReal;
    ds, dc: Double;
begin
  a.Init(0.5, 53);

  RealSinCos(a, s, c);

  ds := Sin(0.5);
  dc := Cos(0.5);
  CheckEquals(ds, s.AsDouble, 0);
  CheckEquals(dc, c.AsDouble, 0);
  CheckEquals(a.BinDigitCount, s.BinDigitCount);
  CheckEquals(a.BinDigitCount, c.BinDigitCount);

  a.Init(2, 53);

  RealSinCos(a, s, c);

  ds := 0.9092974268256816953960;
  dc := -0.4161468365471423869976;
  CheckEquals(ds, s.AsDouble, 0);
  CheckEquals(dc, c.AsDouble, 0);
  CheckEquals(a.BinDigitCount, s.BinDigitCount);
  CheckEquals(a.BinDigitCount, c.BinDigitCount);
end;

procedure TBigRealMathTests.TestRealSinCosHalf128;
var a, s, c: TReal;
    fs, fc: TArray<UInt64>;
begin
  a.Init(0.5, 128);

  RealSinCos(a, s, c);

  fs := GetFraction(s);
  fc := GetFraction(c);
  CheckEquals(128, s.BinDigitCount);
  CheckEquals(-2, s.Exponent);
  CheckEquals(1, s.Signum);
  CheckEquals($f57743a2582f7f43, fs[1]);
  CheckEquals($b25e1b27ec1bdb33, fs[0]);
  CheckEquals(128, c.BinDigitCount);
  CheckEquals(-1, c.Exponent);
  CheckEquals(1, c.Signum);
  CheckEquals($e0a94032dbea7ced, fc[1]);
  CheckEquals($bddd9da2fafad985, fc[0]);
end;

procedure TBigRealMathTests.TestRealSinCosTwo128;
var a, s, c: TReal;
    fs, fc: TArray<UInt64>;
begin
  a.Init(2, 128);

  RealSinCos(a, s, c);

  fs := GetFraction(s);
  fc := GetFraction(c);
  CheckEquals(128, s.BinDigitCount);
  CheckEquals(-1, s.Exponent);
  CheckEquals(1, s.Signum);
  CheckEquals($e8c7b7568da22efd, fs[1]);
  CheckEquals($5c240c4004e4ddcb, fs[0]);
  CheckEquals(128, c.BinDigitCount);
  CheckEquals(-2, c.Exponent);
  CheckEquals(-1, c.Signum);
  CheckEquals($d51132ba9b902521, fc[1]);
  CheckEquals($997c565db9586bb4, fc[0]);
end;

procedure TBigRealMathTests.TestRealSinCosLarge128;
var a, s, c: TReal;
    fs, fc: TArray<UInt64>;
begin
  a.Init(1048576.5, 128);

  RealSinCos(a, s, c);

  fs := GetFraction(s);
  fc := GetFraction(c);
  CheckEquals(128, s.BinDigitCount);
  CheckEquals(-1, s.Exponent);
  CheckEquals(1, s.Signum);
  CheckEquals($be15d8ebe0492119, fs[1]);
  CheckEquals($0e4a55dc75e7cf34, fs[0]);
  CheckEquals(128, c.BinDigitCount);
  CheckEquals(-1, c.Exponent);
  CheckEquals(1, c.Signum);
  CheckEquals($ab798416c7c52d60, fc[1]);
  CheckEquals($bfa5ac42decbd9fb, fc[0]);
end;

procedure TBigRealMathTests.TestRealSinCosQuadrants128;
const angles: array [0..4] of Double = (0.5, 2, 3, 4, 5);
      sinSigns: array [0..4] of Integer = (1, 1, 1, -1, -1);
      cosSigns: array [0..4] of Integer = (1, -1, -1, -1, 1);
var a, s, c, sn, cn: TReal;
    i: Integer;
begin
  i := 0;
  while i < Length(angles) do begin
    a.Init(angles[i], 128);

    RealSinCos(a, s, c);
    RealSinCos(-a, sn, cn);

    CheckEquals(sinSigns[i], s.Signum);
    CheckEquals(cosSigns[i], c.Signum);
    CheckEquals(Sin(angles[i]), s.AsDouble, 1e-15);
    CheckEquals(Cos(angles[i]), c.AsDouble, 1e-15);
    CheckTrue(sn = -s);
    CheckTrue(cn = c);

    Inc(i);
  end;
end;

procedure TBigRealMathTests.TestRealSinCosIdentity;
var a, s, c, one, err, tol: TReal;
    p: Integer;
begin
  p := 128;
  while p <= 256 do begin
    a.Init(2, p);
    one := TReal.One(p);
    tol := one.Mul2Exp(2 - p);

    RealSinCos(a, s, c);
    err := (s * s + c * c - one).Abs;

    CheckEquals(p, s.BinDigitCount);
    CheckEquals(p, c.BinDigitCount);
    CheckTrue(err < tol);

    p := p * 2;
  end;
end;

procedure TBigRealMathTests.TestArcTanZero;
var a, actual: TReal;
begin
  a := TReal.Zero(128);

  actual := RealArcTan(a);

  CheckTrue(actual.IsZeroQ);
  CheckEquals(128, actual.BinDigitCount);
end;

procedure TBigRealMathTests.TestArcTanPrecision;
const precisions: array [0..3] of Integer = (128, 256, 1024, 4096);
var a, actual, expected: TReal;
    i, p: Integer;
begin
  i := 0;
  while i < Length(precisions) do begin
    p := precisions[i];
    a.Init(0.5, p);
    expected := ArcTanHalfReference(p);

    actual := RealArcTan(a);

    CheckEquals(p, actual.BinDigitCount);
    CheckTrue(WithinTwoUlps(actual, expected));

    actual := RealArcTan(-a);

    CheckEquals(p, actual.BinDigitCount);
    CheckTrue(WithinTwoUlps(actual, -expected));

    Inc(i);
  end;
end;

procedure TBigRealMathTests.TestArcTanOne;
var a, actual, expected: TReal;
    n: TInteger;
begin
  a := TReal.One(128);
  n.Init('c90fdaa22168c234c4c6628b80dc1cd1', 16);
  expected.Init(n, 128);
  expected := expected.Mul2Exp(-128);

  actual := RealArcTan(a);

  CheckEquals(128, actual.BinDigitCount);
  CheckTrue(WithinTwoUlps(actual, expected));

  actual := RealArcTan(-a);

  CheckTrue(WithinTwoUlps(actual, -expected));
end;

procedure TBigRealMathTests.TestArcTanReciprocal;
var a, actual, expected: TReal;
begin
  a.Init(2, 256);
  expected := EvalPi(320).Mul2Exp(-1) - ArcTanHalfReference(320);
  expected := expected.BinaryRoundTo(256);

  actual := RealArcTan(a);

  CheckEquals(256, actual.BinDigitCount);
  CheckTrue(WithinTwoUlps(actual, expected));

  actual := RealArcTan(-a);

  CheckTrue(WithinTwoUlps(actual, -expected));
end;

procedure TBigRealMathTests.TestArcTanThreshold;
const
  // Direct Decimal series at 1400 decimal digits for 1/16 + i * 2^-128.
  expectedHex: array [0..2] of String = (
    'ffaaddb967ef4e36cb2792dc0e2e0d41',
    'ffaaddb967ef4e36cb2792dc0e2e0d51',
    'ffaaddb967ef4e36cb2792dc0e2e0d61');
var a, actual, expected, step: TReal;
    n: TInteger;
    i: Integer;
begin
  step := TReal.One(128).Mul2Exp(-128);
  a := TReal.One(128).Mul2Exp(-4) - step;
  i := 0;
  while i < Length(expectedHex) do begin
    n.Init(expectedHex[i], 16);
    expected.Init(n, 128);
    expected := expected.Mul2Exp(-132);

    actual := RealArcTan(a);

    CheckTrue(WithinTwoUlps(actual, expected));

    a := a + step;
    Inc(i);
  end;
end;

procedure TBigRealMathTests.TestArcTanExtreme;
var a, actual, expected: TReal;
begin
  a := TReal.One(128).Mul2Exp(-2000);

  actual := RealArcTan(a);

  CheckTrue(actual = a);
  CheckEquals(128, actual.BinDigitCount);

  actual := RealArcTan(-a);

  CheckTrue(actual = -a);

  a := TReal.One(128).Mul2Exp(2000);
  expected := EvalPi(192).Mul2Exp(-1).BinaryRoundTo(128);

  actual := RealArcTan(a);

  CheckTrue(WithinTwoUlps(actual, expected));
  CheckEquals(128, actual.BinDigitCount);

  actual := RealArcTan(-a);

  CheckTrue(WithinTwoUlps(actual, -expected));
end;

procedure TBigRealMathTests.TestArcTanTiny4096;
var a, actual, expected: TReal;
begin
  a := TReal.One(4160).Mul2Exp(-2000);
  // The next omitted term, a^5/5, is below the 4096-bit result precision.
  expected := (a - a * a * a / 3).BinaryRoundTo(4096);
  a := a.BinaryRoundTo(4096);

  actual := RealArcTan(a);

  CheckEquals(4096, actual.BinDigitCount);
  CheckTrue(actual <> a);
  CheckTrue(WithinTwoUlps(actual, expected));
end;

procedure TBigRealMathTests.Exp128_DecimalStr;
var a: TReal;
    s: String;
begin
  a := RealExp(TReal.One(128));
  s := a.ToDecimalString;
  //  N[Exp[1], Floor[Log[10, 2^128 - 1]]]
  CheckEquals('2.7182818284590452353602874713526624978', s);
end;

procedure TBigRealMathTests.Exp192_DecimalStr;
var a: TReal;
    s: String;
begin
  a := RealExp(TReal.One(192));
  s := a.ToDecimalString;
  CheckEquals('2.71828182845904523536028747135266249775724709369995957497', s);
end;

procedure TBigRealMathTests.Sqrt128;
var a: TReal;
    f: TArray<UInt64>;
begin
  a.Init(2, 128);
  a := RealSqrt(a);

  f := GetFraction(a);
  CheckEquals(2, Length(f));
  CheckEquals($b504f333f9de6484, f[1]);
  CheckEquals($597d89b3754abe9f, f[0]);
end;

{$endregion}

{$region 'TBigCmplxMathTests'}

procedure TBigCmplxMathTests.TestCscReference;
begin
  CheckCmplxReference(CmplxCsc, cNewCmplxCscRe, cNewCmplxCscIm, 4224);
end;

procedure TBigCmplxMathTests.TestSecReference;
begin
  CheckCmplxReference(CmplxSec, cNewCmplxSecRe, cNewCmplxSecIm, 4224);
end;

procedure TBigCmplxMathTests.TestSinhReference;
begin
  CheckCmplxReference(CmplxSinh, cNewCmplxSinhRe, cNewCmplxSinhIm, 4224);
end;

procedure TBigCmplxMathTests.TestCoshReference;
begin
  CheckCmplxReference(CmplxCosh, cNewCmplxCoshRe, cNewCmplxCoshIm, 4224);
end;

procedure TBigCmplxMathTests.TestTanhReference;
begin
  CheckCmplxReference(CmplxTanh, cNewCmplxTanhRe, cNewCmplxTanhIm, 4224);
end;

procedure TBigCmplxMathTests.TestArcCscReference;
begin
  CheckCmplxReference(CmplxArcCsc, cNewCmplxArcCscRe, cNewCmplxArcCscIm, 4224);
end;

procedure TBigCmplxMathTests.TestArcSecReference;
begin
  CheckCmplxReference(CmplxArcSec, cNewCmplxArcSecRe, cNewCmplxArcSecIm, 4224);
end;

procedure TBigCmplxMathTests.TestAddedFunctionsAxes;
const realFunctions: array [0..6] of TRealMathFunction =
        (RealCsc, RealSec, RealSinh, RealCosh, RealTanh, RealArcCsc, RealArcSec);
      cmplxFunctions: array [0..6] of TCmplxMathFunction =
        (CmplxCsc, CmplxSec, CmplxSinh, CmplxCosh, CmplxTanh,
         CmplxArcCsc, CmplxArcSec);
var i: Integer;
    x, zero: TReal;
    z, actual, expected: TCmplx;
begin
  zero := TReal.Zero(128);
  x.Init(2, 128);
  z.Init(x, zero);
  i := 0;
  while i < Length(realFunctions) do begin
    expected.Init(realFunctions[i](x), zero);

    actual := cmplxFunctions[i](z);

    CheckTrue(WithinTwoUlps(actual.Re, expected.Re), IntToStr(i));
    CheckTrue(actual.Im.IsZeroQ, IntToStr(i));
    CheckEquals(128, actual.Re.BinDigitCount);
    CheckEquals(128, actual.Im.BinDigitCount);

    Inc(i);
  end;

  x.Init(0.5, 128);
  z.Init(zero, x);
  expected.Init(zero, RealSin(x));

  actual := CmplxSinh(z);

  CheckTrue(actual.Re.IsZeroQ);
  CheckTrue(WithinTwoUlps(actual.Im, expected.Im));

  expected.Init(RealCos(x), zero);

  actual := CmplxCosh(z);

  CheckTrue(WithinTwoUlps(actual.Re, expected.Re));
  CheckTrue(actual.Im.IsZeroQ);

  expected.Init(zero, RealTan(x));

  actual := CmplxTanh(z);

  CheckTrue(actual.Re.IsZeroQ);
  CheckTrue(WithinTwoUlps(actual.Im, expected.Im));

  z.Init(zero, zero);

  actual := CmplxSinh(z);

  CheckTrue(actual.Re.IsZeroQ);
  CheckTrue(actual.Im.IsZeroQ);

  actual := CmplxTanh(z);

  CheckTrue(actual.Re.IsZeroQ);
  CheckTrue(actual.Im.IsZeroQ);

  actual := CmplxCosh(z);

  CheckTrue(actual.Re = 1.0);
  CheckTrue(actual.Im.IsZeroQ);

  actual := CmplxSec(z);

  CheckTrue(actual.Re = 1.0);
  CheckTrue(actual.Im.IsZeroQ);
end;

procedure TBigCmplxMathTests.TestAddedFunctionsMixedPrecision;
const functions: array [0..6] of TCmplxMathFunction =
        (CmplxCsc, CmplxSec, CmplxSinh, CmplxCosh, CmplxTanh,
         CmplxArcCsc, CmplxArcSec);
      reRefs: array [0..6] of String =
        (cNewCmplxCscRe, cNewCmplxSecRe, cNewCmplxSinhRe, cNewCmplxCoshRe,
         cNewCmplxTanhRe, cNewCmplxArcCscRe, cNewCmplxArcSecRe);
      imRefs: array [0..6] of String =
        (cNewCmplxCscIm, cNewCmplxSecIm, cNewCmplxSinhIm, cNewCmplxCoshIm,
         cNewCmplxTanhIm, cNewCmplxArcCscIm, cNewCmplxArcSecIm);
var i, j, p: Integer;
    re, im: TReal;
    z, actual, expected: TCmplx;
begin
  j := 0;
  while j < 3 do begin
    if j = 0 then begin
      re.Init(0.5, 256);
      im.Init(0.25, 128);
    end else if j = 1 then begin
      re.Init(0.5, 128);
      im.Init(0.25, 256);
    end else begin
      re.Init(0.5, 53);
      im.Init(0.25, 53);
    end;
    p := im.BinDigitCount;
    if re.BinDigitCount < p then p := re.BinDigitCount;
    z.Init(re, im);
    i := 0;
    while i < Length(functions) do begin
      expected.Init(ReferenceReal(reRefs[i], p, 4224),
        ReferenceReal(imRefs[i], p, 4224));

      actual := functions[i](z);

      CheckEquals(p, actual.Re.BinDigitCount);
      CheckEquals(p, actual.Im.BinDigitCount);
      CheckTrue(CmplxWithinTwoUlps(actual, expected), IntToStr(i));

      Inc(i);
    end;
    Inc(j);
  end;
end;

procedure TBigCmplxMathTests.TestAddedFunctionsSymmetry;
const functions: array [0..6] of TCmplxMathFunction =
        (CmplxCsc, CmplxSec, CmplxSinh, CmplxCosh, CmplxTanh,
         CmplxArcCsc, CmplxArcSec);
var i: Integer;
    re, im: TReal;
    z, positive, actual, expected: TCmplx;
begin
  re.Init(0.5, 256);
  im.Init(0.25, 256);
  z.Init(re, im);
  i := 0;
  while i < Length(functions) do begin
    positive := functions[i](z);

    actual := functions[i](z.Conjugate);

    CheckTrue(CmplxWithinTwoUlps(actual, positive.Conjugate), IntToStr(i));

    if (i = 1) or (i = 3) then
      expected := positive
    else if i = 6 then
      expected.Init(EvalPi(256) - positive.Re, -positive.Im)
    else
      expected := -positive;

    actual := functions[i](-z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected), IntToStr(i));

    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestReciprocalTrigTiny;
var x, tiny, s, c: TReal;
    z, actual, expected: TCmplx;
begin
  x.Init(0.5, 256);
  tiny := TReal.One(256).Mul2Exp(-2000);
  RealSinCos(x, s, c);
  z.Init(x.BinaryRoundTo(128), tiny.BinaryRoundTo(128));
  expected.Init(s.Reciprocal.BinaryRoundTo(128),
    (-(c * tiny) / (s * s)).BinaryRoundTo(128));

  actual := CmplxCsc(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  expected.Init(c.Reciprocal.BinaryRoundTo(128),
    (s * tiny / (c * c)).BinaryRoundTo(128));

  actual := CmplxSec(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));
end;

procedure TBigCmplxMathTests.TestReciprocalTrigNearPoles;
var piVal, x, y, delta: TReal;
    z, actual, expected: TCmplx;
begin
  piVal := ReferenceReal(cPiWide, 1280, 4224);
  x := piVal.BinaryRoundTo(256);
  y := TReal.One(1280).Mul2Exp(-300);
  delta := piVal - x.BinaryRoundTo(1280);
  expected.Init(delta, -y);
  expected := expected.Reciprocal;
  expected.Init(expected.Re.BinaryRoundTo(256), expected.Im.BinaryRoundTo(256));
  z.Init(x, y.BinaryRoundTo(256));

  actual := CmplxCsc(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  piVal := piVal.Mul2Exp(-1);
  x := piVal.BinaryRoundTo(256);
  delta := piVal - x.BinaryRoundTo(1280);
  expected.Init(delta, -y);
  expected := expected.Reciprocal;
  expected.Init(expected.Re.BinaryRoundTo(256), expected.Im.BinaryRoundTo(256));
  z.Init(x, y.BinaryRoundTo(256));

  actual := CmplxSec(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));
end;

procedure TBigCmplxMathTests.TestHyperbolicTiny;
var x, tiny, sh, ch: TReal;
    z, actual, expected: TCmplx;
begin
  x.Init(0.5, 256);
  tiny := TReal.One(256).Mul2Exp(-2000);
  sh := RealSinh(x);
  ch := RealCosh(x);
  z.Init(x.BinaryRoundTo(128), tiny.BinaryRoundTo(128));
  expected.Init(sh.BinaryRoundTo(128), (ch * tiny).BinaryRoundTo(128));

  actual := CmplxSinh(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  expected.Init(ch.BinaryRoundTo(128), (sh * tiny).BinaryRoundTo(128));

  actual := CmplxCosh(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  expected.Init((sh / ch).BinaryRoundTo(128), (tiny / (ch * ch)).BinaryRoundTo(128));

  actual := CmplxTanh(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  z.Init(tiny.BinaryRoundTo(128), tiny.BinaryRoundTo(128));

  actual := CmplxSinh(z);

  CheckTrue(CmplxWithinTwoUlps(actual, z));

  actual := CmplxTanh(z);

  CheckTrue(CmplxWithinTwoUlps(actual, z));

  expected.Init(TReal.One(128), (tiny * tiny).BinaryRoundTo(128));

  actual := CmplxCosh(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));
end;

procedure TBigCmplxMathTests.TestHyperbolicLarge;
var i: Integer;
    x, y, halfExp, s, c: TReal;
    z, actual, expected: TCmplx;
begin
  x.Init(1000, 384);
  y.Init(0.5, 384);
  halfExp := RealExp(x).Mul2Exp(-1);
  RealSinCos(y, s, c);
  expected.Init((halfExp * c).BinaryRoundTo(128), (halfExp * s).BinaryRoundTo(128));
  i := 0;
  while i < 2 do begin
    if i = 1 then begin
      x := -x;
      expected.Re := -expected.Re;
    end;
    z.Init(x.BinaryRoundTo(128), y.BinaryRoundTo(128));

    actual := CmplxSinh(z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected));

    if i = 1 then expected := -expected;

    actual := CmplxCosh(z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected));

    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestTanhLargeReal;
var i: Integer;
    x, y, one, tiny: TReal;
    z, actual, expected: TCmplx;
begin
  x.Init(1000, 128);
  y.Init(0.5, 128);
  one := TReal.One(128);
  tiny := ReferenceReal(cTanLargeImaginaryRe, 128, 4224);
  i := 0;
  while i < 2 do begin
    if i = 1 then x := -x;
    expected.Init(one, tiny);
    expected.Re.Signum := x.Signum;
    z.Init(x, y);

    actual := CmplxTanh(z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected));

    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestTanhNearPoles;
var halfPi, x, y, delta: TReal;
    z, actual, expected: TCmplx;
begin
  halfPi := ReferenceReal(cPiWide, 1280, 4224).Mul2Exp(-1);
  y := halfPi.BinaryRoundTo(256);
  x := TReal.One(1280).Mul2Exp(-300);
  delta := halfPi - y.BinaryRoundTo(1280);
  expected.Init(x, -delta);
  expected := expected.Reciprocal;
  expected.Init(expected.Re.BinaryRoundTo(256), expected.Im.BinaryRoundTo(256));
  z.Init(x.BinaryRoundTo(256), y);

  actual := CmplxTanh(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));
end;

procedure TBigCmplxMathTests.TestReciprocalInverseEndpoints;
var i: Integer;
    one, zero, halfPi, piVal: TReal;
    z, actual, expected: TCmplx;
begin
  one := TReal.One(256);
  zero := TReal.Zero(256);
  piVal := ReferenceReal(cPiWide, 256, 4224);
  halfPi := piVal.Mul2Exp(-1);
  i := 0;
  while i < 2 do begin
    if i = 1 then one := -one;
    z.Init(one, zero);
    expected.Init(halfPi, zero);
    expected.Re.Signum := one.Signum;

    actual := CmplxArcCsc(z);

    CheckTrue(WithinTwoUlps(actual.Re, expected.Re));
    CheckTrue(actual.Im.IsZeroQ);

    actual := CmplxArcSec(z);

    if i = 0 then
      CheckTrue(actual.Re.IsZeroQ)
    else
      CheckTrue(WithinTwoUlps(actual.Re, piVal));
    CheckTrue(actual.Im.IsZeroQ);

    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestReciprocalInverseCuts;
var i, j: Integer;
    x, tiny, halfPi, acoshTwo, cutRe: TReal;
    z, actual, expected: TCmplx;
begin
  halfPi := ReferenceReal(cPiWide, 256, 4224).Mul2Exp(-1);
  acoshTwo := RealLn(2 * TReal.One(384) + RealSqrt(3 * TReal.One(384)));
  tiny := TReal.One(384).Mul2Exp(-2000);
  cutRe := (4 * tiny / RealSqrt(3 * TReal.One(384))).BinaryRoundTo(256);
  i := 0;
  while i < 2 do begin
    x.Init(0.5, 256);
    if i = 1 then x := -x;
    j := -1;
    while j <= 1 do begin
      z.Init(x, (j * tiny).BinaryRoundTo(256));
      expected.Init(halfPi, acoshTwo.BinaryRoundTo(256));
      expected.Re.Signum := x.Signum;
      if j = 0 then
        expected.Im.Signum := -x.Signum
      else
        expected.Im.Signum := -j;

      actual := CmplxArcCsc(z);

      CheckTrue(WithinTwoUlps(actual.Re, expected.Re),
        Format('ArcCsc real, i=%d j=%d', [i, j]));
      CheckTrue(WithinTwoUlps(actual.Im, expected.Im),
        Format('ArcCsc imaginary, i=%d j=%d', [i, j]));

      expected.Init(halfPi - expected.Re, -expected.Im);
      if (i = 0) and (j <> 0) then expected.Re := cutRe;

      actual := CmplxArcSec(z);

      CheckTrue(WithinTwoUlps(actual.Re, expected.Re),
        Format('ArcSec real, i=%d j=%d', [i, j]));
      CheckTrue(WithinTwoUlps(actual.Im, expected.Im),
        Format('ArcSec imaginary, i=%d j=%d', [i, j]));
      if (i = 0) and (j = 0) then
        CheckTrue(actual.Re.IsZeroQ, 'ArcSec real on positive cut');

      Inc(j);
    end;
    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestReciprocalInverseNearBranchPoints;
var i: Integer;
    one, tiny, root, halfPi, x: TReal;
    z, actual, expected: TCmplx;
begin
  one := TReal.One(128);
  tiny := one.Mul2Exp(-2000);
  root := one.Mul2Exp(-1000);
  halfPi := ReferenceReal(cPiWide, 128, 4224).Mul2Exp(-1);
  i := 0;
  while i < 2 do begin
    if i = 1 then tiny := -tiny;
    z.Init(one, tiny);
    expected.Init(halfPi, -root);
    expected.Im.Signum := -tiny.Signum;

    actual := CmplxArcCsc(z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected));

    expected.Init(root, root);
    expected.Im.Signum := tiny.Signum;

    actual := CmplxArcSec(z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected));

    Inc(i);
  end;

  x := TReal.One(256) + TReal.One(256).Mul2Exp(-200);
  root := RealArcTan(RealSqrt((x.BinaryRoundTo(512) - TInteger(1)) *
    (x.BinaryRoundTo(512) + TInteger(1)))).BinaryRoundTo(256);
  z.Init(x, TReal.Zero(256));

  actual := CmplxArcSec(z);

  CheckTrue(WithinTwoUlps(actual.Re, root));
  CheckTrue(actual.Im.IsZeroQ);
end;

procedure TBigCmplxMathTests.TestReciprocalInverseExtreme;
var i: Integer;
    tiny, halfPi, logLarge: TReal;
    z, actual, expected: TCmplx;
begin
  tiny := TReal.One(128).Mul2Exp(-2000);
  halfPi := ReferenceReal(cPiWide, 128, 4224).Mul2Exp(-1);
  logLarge := (2001 * RealLn(2 * TReal.One(256))).BinaryRoundTo(128);
  i := 0;
  while i < 2 do begin
    if i = 1 then tiny := -tiny;
    z.Init(TReal.Zero(128), tiny);
    expected.Init(TReal.Zero(128), -logLarge);
    expected.Im.Signum := -tiny.Signum;

    actual := CmplxArcCsc(z);

    CheckTrue(actual.Re.IsZeroQ);
    CheckTrue(WithinTwoUlps(actual.Im, expected.Im));

    expected.Init(halfPi, -expected.Im);

    actual := CmplxArcSec(z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected));

    z.Im := tiny.Reciprocal;
    expected.Init(TReal.Zero(128), -tiny);

    actual := CmplxArcCsc(z);

    CheckTrue(actual.Re.IsZeroQ);
    CheckTrue(WithinTwoUlps(actual.Im, expected.Im));

    expected.Init(halfPi, tiny);

    actual := CmplxArcSec(z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected));

    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestAddedFunctionsRoundTrips;
var x, y: TReal;
    z, value, actual: TCmplx;
begin
  x.Init(0.5, 384);
  y.Init(0.25, 384);
  z.Init(x, y);

  value := CmplxArcCsc(z);
  actual := CmplxCsc(value);

  CheckTrue(WithinTwoUlps(actual.Re.BinaryRoundTo(256), x.BinaryRoundTo(256)));
  CheckTrue(WithinTwoUlps(actual.Im.BinaryRoundTo(256), y.BinaryRoundTo(256)));

  value := CmplxArcSec(z);
  actual := CmplxSec(value);

  CheckTrue(WithinTwoUlps(actual.Re.BinaryRoundTo(256), x.BinaryRoundTo(256)));
  CheckTrue(WithinTwoUlps(actual.Im.BinaryRoundTo(256), y.BinaryRoundTo(256)));
end;

procedure TBigCmplxMathTests.TestAddedFunctionsSingularities;
const functions: array [0..2] of TCmplxMathFunction =
        (CmplxCsc, CmplxArcCsc, CmplxArcSec);
var i: Integer;
    z, actual: TCmplx;
    raised: Boolean;
begin
  z.Init(TReal.Zero(128), TReal.Zero(128));
  i := 0;
  while i < Length(functions) do begin
    raised := False;

    try
      actual := functions[i](z);
    except
      on EDivByZero do raised := True;
    end;

    CheckTrue(raised, IntToStr(i));

    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestSinReference;
begin
  CheckCmplxReference(CmplxSin, cCmplxSinRe, cCmplxSinIm);
end;

procedure TBigCmplxMathTests.TestCosReference;
begin
  CheckCmplxReference(CmplxCos, cCmplxCosRe, cCmplxCosIm);
end;

procedure TBigCmplxMathTests.TestTanReference;
begin
  CheckCmplxReference(CmplxTan, cCmplxTanRe, cCmplxTanIm);
end;

procedure TBigCmplxMathTests.TestCotReference;
begin
  CheckCmplxReference(CmplxCot, cCmplxCotRe, cCmplxCotIm);
end;

procedure TBigCmplxMathTests.TestArcSinReference;
begin
  CheckCmplxReference(CmplxArcSin, cCmplxArcSinRe, cCmplxArcSinIm);
end;

procedure TBigCmplxMathTests.TestArcCosReference;
begin
  CheckCmplxReference(CmplxArcCos, cCmplxArcCosRe, cCmplxArcCosIm);
end;

procedure TBigCmplxMathTests.TestArcTanReference;
begin
  CheckCmplxReference(CmplxArcTan, cCmplxArcTanRe, cCmplxArcTanIm);
end;

procedure TBigCmplxMathTests.TestArcCotReference;
begin
  CheckCmplxReference(CmplxArcCot, cCmplxArcCotRe, cCmplxArcCotIm);
end;

procedure TBigCmplxMathTests.TestSin4096;
var x, y: TReal;
    z, actual, expected: TCmplx;
begin
  x.Init(0.5, 4096);
  y.Init(0.25, 4096);
  z.Init(x, y);
  expected.Init(ReferenceReal(cCmplxSinReWide, 4096, 4224),
    ReferenceReal(cCmplxSinImWide, 4096, 4224));

  actual := CmplxSin(z);

  CheckEquals(4096, actual.Re.BinDigitCount);
  CheckEquals(4096, actual.Im.BinDigitCount);
  CheckTrue(CmplxWithinTwoUlps(actual, expected));
end;

procedure TBigCmplxMathTests.TestTrigAxes;
const functions: array [0..7] of TCmplxMathFunction =
        (CmplxSin, CmplxCos, CmplxTan, CmplxCot,
         CmplxArcSin, CmplxArcCos, CmplxArcTan, CmplxArcCot);
      realFunctions: array [0..7] of TRealMathFunction =
        (RealSin, RealCos, RealTan, RealCot,
         RealArcSin, RealArcCos, RealArcTan, RealArcCot);
var i: Integer;
    x, zero, expected: TReal;
    z, actual: TCmplx;
begin
  x.Init(0.5, 256);
  zero := TReal.Zero(256);
  z.Init(x, zero);
  i := 0;
  while i < Length(functions) do begin
    expected := realFunctions[i](x);

    actual := functions[i](z);

    CheckTrue(WithinTwoUlps(actual.Re, expected));
    CheckTrue(actual.Im.IsZeroQ);
    CheckEquals(256, actual.Re.BinDigitCount);
    CheckEquals(256, actual.Im.BinDigitCount);

    Inc(i);
  end;

  z.Init(zero, x);
  actual := CmplxSin(z);

  CheckTrue(actual.Re.IsZeroQ);
  CheckTrue(actual.Im > zero);

  actual := CmplxCos(z);

  CheckTrue(actual.Re > 1);
  CheckTrue(actual.Im.IsZeroQ);

  actual := CmplxTan(z);

  CheckTrue(actual.Re.IsZeroQ);
  CheckTrue(actual.Im > zero);

  actual := CmplxCot(z);

  CheckTrue(actual.Re.IsZeroQ);
  CheckTrue(actual.Im < zero);

  z.Init(zero, zero);
  actual := CmplxArcCot(z);

  CheckTrue(WithinTwoUlps(actual.Re, EvalPi(256).Mul2Exp(-1)));
  CheckTrue(actual.Im.IsZeroQ);
  CheckEquals(256, actual.Re.BinDigitCount);
  CheckEquals(256, actual.Im.BinDigitCount);
end;

procedure TBigCmplxMathTests.TestTrigMixedPrecision;
const functions: array [0..7] of TCmplxMathFunction =
        (CmplxSin, CmplxCos, CmplxTan, CmplxCot,
         CmplxArcSin, CmplxArcCos, CmplxArcTan, CmplxArcCot);
var i, j: Integer;
    x, y: TReal;
    z, uniform, actual, expected: TCmplx;
begin
  i := 0;
  while i < 2 do begin
    if i = 0 then begin
      x.Init(0.5, 256);
      y.Init(0.25, 128);
    end else begin
      x.Init(0.5, 128);
      y.Init(0.25, 256);
    end;
    z.Init(x, y);
    uniform.Init(x.BinaryRoundTo(128), y.BinaryRoundTo(128));
    j := 0;
    while j < Length(functions) do begin
      expected := functions[j](uniform);

      actual := functions[j](z);

      CheckEquals(128, actual.Re.BinDigitCount);
      CheckEquals(128, actual.Im.BinDigitCount);
      CheckTrue(CmplxWithinTwoUlps(actual, expected));

      Inc(j);
    end;
    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestTrigSymmetry;
const functions: array [0..7] of TCmplxMathFunction =
        (CmplxSin, CmplxCos, CmplxTan, CmplxCot,
         CmplxArcSin, CmplxArcCos, CmplxArcTan, CmplxArcCot);
var i: Integer;
    x, y, piVal: TReal;
    z, a, actual, expected: TCmplx;
begin
  x.Init(0.5, 256);
  y.Init(0.25, 256);
  piVal := ReferenceReal(cPiWide, 256, 4224);
  z.Init(x, y);
  i := 0;
  while i < Length(functions) do begin
    a := functions[i](z);

    actual := functions[i](z.Conjugate);

    CheckTrue(CmplxWithinTwoUlps(actual, a.Conjugate), IntToStr(i));

    if i = 1 then
      expected := a
    else if i = 5 then
      expected.Init(piVal - a.Re, -a.Im)
    else
      expected := -a;

    actual := functions[i](-z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected), IntToStr(i));

    actual := functions[i](-z.Conjugate);

    CheckTrue(CmplxWithinTwoUlps(actual, expected.Conjugate), IntToStr(i));

    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestTrigRoundTrips;
const functions: array [0..3] of TCmplxMathFunction =
        (CmplxSin, CmplxCos, CmplxTan, CmplxCot);
      inverses: array [0..3] of TCmplxMathFunction =
        (CmplxArcSin, CmplxArcCos, CmplxArcTan, CmplxArcCot);
var i: Integer;
    x, y, tol: TReal;
    z, actual: TCmplx;
begin
  x.Init(0.5, 256);
  y.Init(0.25, 256);
  tol := TReal.One(256).Mul2Exp(-248);
  z.Init(x, y);
  i := 0;
  while i < Length(functions) do begin
    actual := functions[i](inverses[i](z));

    CheckTrue((actual.Re - x).Abs < tol, IntToStr(i));
    CheckTrue((actual.Im - y).Abs < tol, IntToStr(i));

    actual := inverses[i](functions[i](z));

    CheckTrue((actual.Re - x).Abs < tol, IntToStr(i));
    CheckTrue((actual.Im - y).Abs < tol, IntToStr(i));

    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestInverseRealCuts;
var i, j: Integer;
    x, y, zero, one, halfPi, piVal, acoshTwo: TReal;
    z, actual, expected: TCmplx;
begin
  one := TReal.One(384);
  piVal := ReferenceReal(cPiWide, 256, 4224);
  halfPi := piVal.Mul2Exp(-1);
  acoshTwo := RealLn(2 * one + RealSqrt(3 * one)).BinaryRoundTo(256);
  zero := TReal.Zero(256);
  i := 0;
  while i < 2 do begin
    x := one.Mul2Exp(1).BinaryRoundTo(256);
    if i = 1 then x := -x;
    z.Init(x, zero);
    expected.Init(halfPi, -acoshTwo);
    if i = 1 then expected := -expected;

    actual := CmplxArcSin(z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected));

    actual := CmplxArcCos(z);
    expected.Init((piVal - piVal.Mul2Exp(-1) - expected.Re), -expected.Im);

    CheckTrue(CmplxWithinTwoUlps(actual, expected));

    j := 0;
    while j < 2 do begin
      y := one.Mul2Exp(-2000).BinaryRoundTo(256);
      expected.Init(halfPi, acoshTwo);
      if i = 1 then expected.Re := -expected.Re;
      if j = 1 then begin
        y := -y;
        expected.Im := -expected.Im;
      end;
      z.Init(x, y);

      actual := CmplxArcSin(z);

      CheckTrue(CmplxWithinTwoUlps(actual, expected));

      actual := CmplxArcCos(z);
      expected.Init(piVal.Mul2Exp(-1) - expected.Re, -expected.Im);

      CheckTrue(CmplxWithinTwoUlps(actual, expected));

      Inc(j);
    end;
    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestInverseImaginaryCuts;
var i, j: Integer;
    one, halfPi, lnThreeHalf, x, y: TReal;
    z, actual, expected: TCmplx;
begin
  one := TReal.One(384);
  halfPi := ReferenceReal(cPiWide, 256, 4224).Mul2Exp(-1);
  lnThreeHalf := RealLn(3 * one).Mul2Exp(-1).BinaryRoundTo(256);
  i := 0;
  while i < 2 do begin
    y := one.Mul2Exp(1).BinaryRoundTo(256);
    expected.Init(halfPi, lnThreeHalf);
    if i = 1 then begin
      y := -y;
      expected.Im := -expected.Im;
    end;
    z.Init(TReal.Zero(256), y);

    actual := CmplxArcTan(z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected));

    z.Im := y.Mul2Exp(-2);
    expected.Im := -expected.Im;

    actual := CmplxArcCot(z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected));

    j := 0;
    while j < 2 do begin
      x := one.Mul2Exp(-2000).BinaryRoundTo(256);
      expected.Init(halfPi, lnThreeHalf);
      if i = 1 then expected.Im := -expected.Im;
      if j = 1 then begin
        x := -x;
        expected.Re := -expected.Re;
      end;
      z.Init(x, y);

      actual := CmplxArcTan(z);

      CheckTrue(CmplxWithinTwoUlps(actual, expected));

      z.Im := y.Mul2Exp(-2);
      expected.Im := -expected.Im;

      actual := CmplxArcCot(z);

      CheckTrue(CmplxWithinTwoUlps(actual, expected));

      Inc(j);
    end;
    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestInverseNearBranchPoints;
var one, tiny, root, halfPi, lnTwo: TReal;
    z, actual, expected: TCmplx;
begin
  one := TReal.One(128);
  tiny := one.Mul2Exp(-2000);
  root := one.Mul2Exp(-1000);
  halfPi := ReferenceReal(cPiWide, 128, 4224).Mul2Exp(-1);
  z.Init(one, tiny);
  expected.Init(halfPi, root);

  actual := CmplxArcSin(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  expected.Init(root, -root);

  actual := CmplxArcCos(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  z.Init(tiny, one);
  lnTwo := RealLn(TReal.One(256).Mul2Exp(1));
  expected.Init(halfPi.Mul2Exp(-1), (2001 * lnTwo).Mul2Exp(-1).BinaryRoundTo(128));

  actual := CmplxArcTan(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));
end;

procedure TBigCmplxMathTests.TestTrigTiny;
var x, tiny, s, c: TReal;
    z, actual, expected: TCmplx;
begin
  x.Init(0.5, 256);
  tiny := TReal.One(256).Mul2Exp(-2000);
  RealSinCos(x, s, c);
  z.Init(x.BinaryRoundTo(128), tiny.BinaryRoundTo(128));
  expected.Init(s.BinaryRoundTo(128), (c * tiny).BinaryRoundTo(128));

  actual := CmplxSin(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  expected.Init(c.BinaryRoundTo(128), (-(s * tiny)).BinaryRoundTo(128));

  actual := CmplxCos(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  expected.Init((s / c).BinaryRoundTo(128), (tiny / (c * c)).BinaryRoundTo(128));

  actual := CmplxTan(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  expected.Init((c / s).BinaryRoundTo(128), (-tiny / (s * s)).BinaryRoundTo(128));

  actual := CmplxCot(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));
end;

procedure TBigCmplxMathTests.TestInverseTiny;
var tiny, halfPi: TReal;
    z, actual, expected: TCmplx;
begin
  tiny := TReal.One(128).Mul2Exp(-2000);
  halfPi := ReferenceReal(cPiWide, 128, 4224).Mul2Exp(-1);
  z.Init(tiny, tiny);

  actual := CmplxArcSin(z);

  CheckTrue(CmplxWithinTwoUlps(actual, z));

  actual := CmplxArcTan(z);

  CheckTrue(CmplxWithinTwoUlps(actual, z));

  expected.Init(halfPi, -tiny);

  actual := CmplxArcCos(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  actual := CmplxArcCot(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));
end;

procedure TBigCmplxMathTests.TestInverseLarge;
var huge, tiny, quarterPi, lnTwo, im: TReal;
    z, actual, expected: TCmplx;
begin
  huge := TReal.One(128).Mul2Exp(2000);
  tiny := TReal.One(128).Mul2Exp(-2001);
  quarterPi := ReferenceReal(cPiWide, 128, 4224).Mul2Exp(-2);
  lnTwo := ReferenceReal(cLnTwo, 384);
  im := (4003 * lnTwo).Mul2Exp(-1).BinaryRoundTo(128);
  z.Init(huge, huge);
  expected.Init(quarterPi, im);

  actual := CmplxArcSin(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  expected.Im := -im;

  actual := CmplxArcCos(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  expected.Init(quarterPi.Mul2Exp(1), tiny);

  actual := CmplxArcTan(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  expected.Init(tiny, -tiny);

  actual := CmplxArcCot(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));
end;

procedure TBigCmplxMathTests.TestArcCosNearRealCut;
var one, tiny, root, re, im: TReal;
    z, actual, expected: TCmplx;
begin
  one := TReal.One(256);
  tiny := one.Mul2Exp(-2000);
  root := RealSqrt(3 * one);
  re := tiny / root;
  im := RealLn(2 * one + root);
  z.Init(one.Mul2Exp(1).BinaryRoundTo(128), tiny.BinaryRoundTo(128));
  expected.Init(re.BinaryRoundTo(128), (-im).BinaryRoundTo(128));

  actual := CmplxArcCos(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  actual := CmplxArcCos(z.Conjugate);

  CheckTrue(CmplxWithinTwoUlps(actual, expected.Conjugate));
end;

procedure TBigCmplxMathTests.TestSinCosLargeImaginary;
var x, y: TReal;
    z, actual, expected: TCmplx;
begin
  x.Init(0.5, 1024);
  y.Init(1.75, 1024);
  z.Init(x, y);
  expected.Init(ReferenceReal(cSinLargeImaginaryRe, 1024),
    ReferenceReal(cSinLargeImaginaryIm, 1024));

  actual := CmplxSin(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  expected.Init(ReferenceReal(cCosLargeImaginaryRe, 1024),
    ReferenceReal(cCosLargeImaginaryIm, 1024));

  actual := CmplxCos(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));
end;

procedure TBigCmplxMathTests.TestTanCotLargeImaginary;
var i: Integer;
    x, y, one, tiny: TReal;
    z, actual, expected: TCmplx;
begin
  x.Init(0.5, 128);
  y.Init(1000, 128);
  one := TReal.One(128);
  tiny := ReferenceReal(cTanLargeImaginaryRe, 128, 4224);
  i := 0;
  while i < 2 do begin
    if i = 1 then y := -y;
    z.Init(x, y);
    expected.Init(tiny, one);
    expected.Im.Signum := y.Signum;

    actual := CmplxTan(z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected));

    expected.Im := -expected.Im;

    actual := CmplxCot(z);

    CheckTrue(CmplxWithinTwoUlps(actual, expected));

    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestTanCotNearPoles;
var one, halfPi, x, y, delta, d: TReal;
    z, actual, expected: TCmplx;
begin
  one := TReal.One(1280);
  halfPi := ReferenceReal(cPiWide, 1280, 4224).Mul2Exp(-1);
  x := halfPi.BinaryRoundTo(256);
  y := one.Mul2Exp(-300);
  delta := halfPi - x.BinaryRoundTo(1280);
  d := delta * delta + y * y;
  z.Init(x, y.BinaryRoundTo(256));
  expected.Init((delta / d).BinaryRoundTo(256), (y / d).BinaryRoundTo(256));

  actual := CmplxTan(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));

  expected.Init(delta.BinaryRoundTo(256), (-y).BinaryRoundTo(256));

  actual := CmplxCot(z);

  CheckTrue(CmplxWithinTwoUlps(actual, expected));
end;

procedure TBigCmplxMathTests.TestTrigSingularities;
const functions: array [0..2] of TCmplxMathFunction =
        (CmplxCot, CmplxArcTan, CmplxArcCot);
var i, j: Integer;
    z, actual: TCmplx;
    raised: Boolean;
begin
  i := 0;
  while i < Length(functions) do begin
    j := 0;
    while j < 2 do begin
      z.Init(TReal.Zero(128), TReal.Zero(128));
      if i <> 0 then begin
        z.Im := TReal.One(128);
        if j = 1 then z.Im := -z.Im;
      end;
      raised := False;

      try
        actual := functions[i](z);
      except
        on EDivByZero do raised := True;
      end;

      CheckTrue(raised, IntToStr(i));

      Inc(j);
    end;
    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestArgZero;
var z: TCmplx;
    actual: TReal;
begin
  z.Init(TReal.Zero(256), TReal.Zero(128));

  actual := CmplxArg(z);

  CheckTrue(actual.IsZeroQ);
  CheckEquals(128, actual.BinDigitCount);
end;

procedure TBigCmplxMathTests.TestArgAxes;
var z: TCmplx;
    x, y, actual, piVal, expected: TReal;
begin
  x := TReal.One(256);
  y := TReal.Zero(128);
  z.Init(x, y);

  actual := CmplxArg(z);

  CheckTrue(actual.IsZeroQ);
  CheckEquals(128, actual.BinDigitCount);

  piVal := EvalPi(192);
  z.Init(-x, y);

  actual := CmplxArg(z);
  expected := piVal.BinaryRoundTo(128);

  CheckTrue(WithinTwoUlps(actual, expected));
  CheckEquals(128, actual.BinDigitCount);

  x := TReal.Zero(256);
  y := TReal.One(128);
  z.Init(x, y);

  actual := CmplxArg(z);
  expected := piVal.Mul2Exp(-1).BinaryRoundTo(128);

  CheckTrue(WithinTwoUlps(actual, expected));
  CheckEquals(128, actual.BinDigitCount);

  z.Init(x, -y);

  actual := CmplxArg(z);

  CheckTrue(WithinTwoUlps(actual, -expected));
  CheckEquals(128, actual.BinDigitCount);
end;

procedure TBigCmplxMathTests.TestArgQuadrants;
const
  reValues: array [0..7] of Integer = (2, 1, -2, -1, -2, -1, 2, 1);
  imValues: array [0..7] of Integer = (1, 2, 1, 2, -1, -2, -1, -2);
var z: TCmplx;
    x, y, actual, phi, piVal: TReal;
    expected: array [0..7] of TReal;
    i: Integer;
begin
  phi := ArcTanHalfReference(320);
  piVal := EvalPi(320);
  expected[0] := phi;
  expected[1] := piVal.Mul2Exp(-1) - phi;
  expected[2] := piVal - phi;
  expected[3] := piVal.Mul2Exp(-1) + phi;
  expected[4] := -expected[2];
  expected[5] := -expected[3];
  expected[6] := -expected[0];
  expected[7] := -expected[1];

  i := 0;
  while i < Length(reValues) do begin
    x.Init(reValues[i], 256);
    y.Init(imValues[i], 256);
    z.Init(x, y);
    expected[i] := expected[i].BinaryRoundTo(256);

    actual := CmplxArg(z);

    CheckEquals(256, actual.BinDigitCount);
    CheckTrue(WithinTwoUlps(actual, expected[i]));

    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestArgEqualComponents;
var z: TCmplx;
    one, quarterPi, actual: TReal;
begin
  one := TReal.One(128);
  quarterPi := EvalPi(192).Mul2Exp(-2);
  z.Init(one, one);

  actual := CmplxArg(z);

  CheckTrue(WithinTwoUlps(actual, quarterPi.BinaryRoundTo(128)));

  z.Init(-one, one);

  actual := CmplxArg(z);

  CheckTrue(WithinTwoUlps(actual, (3 * quarterPi).BinaryRoundTo(128)));

  z.Init(-one, -one);

  actual := CmplxArg(z);

  CheckTrue(WithinTwoUlps(actual, (-3 * quarterPi).BinaryRoundTo(128)));

  z.Init(one, -one);

  actual := CmplxArg(z);

  CheckTrue(WithinTwoUlps(actual, -quarterPi.BinaryRoundTo(128)));
end;

procedure TBigCmplxMathTests.TestArgMixedPrecision;
var z: TCmplx;
    x, y, actual, expected: TReal;
begin
  x.Init(2, 256);
  y := TReal.One(128);
  z.Init(x, y);
  expected := ArcTanHalfReference(128);

  actual := CmplxArg(z);

  CheckEquals(128, actual.BinDigitCount);
  CheckTrue(WithinTwoUlps(actual, expected));

  x.Init(2, 128);
  y := TReal.One(256);
  z.Init(x, y);

  actual := CmplxArg(z);

  CheckEquals(128, actual.BinDigitCount);
  CheckTrue(WithinTwoUlps(actual, expected));
end;

procedure TBigCmplxMathTests.TestArgScaling;
const scales: array [0..2] of Integer = (-2000, 0, 2000);
var z: TCmplx;
    one, actual, expected: TReal;
    i: Integer;
begin
  expected := ArcTanHalfReference(256);
  i := 0;
  while i < Length(scales) do begin
    one := TReal.One(256).Mul2Exp(scales[i]);
    z.Init(one.Mul2Exp(1), one);

    actual := CmplxArg(z);

    CheckEquals(256, actual.BinDigitCount);
    CheckTrue(WithinTwoUlps(actual, expected));

    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestArgTiny;
var z: TCmplx;
    one, tiny, actual, piVal: TReal;
begin
  one := TReal.One(128);
  tiny := one.Mul2Exp(-2000);
  z.Init(one, tiny);

  actual := CmplxArg(z);

  CheckTrue(actual = tiny);
  CheckEquals(128, actual.BinDigitCount);

  z.Init(one, -tiny);

  actual := CmplxArg(z);

  CheckTrue(actual = -tiny);

  piVal := EvalPi(192).BinaryRoundTo(128);
  z.Init(-one, tiny);

  actual := CmplxArg(z);

  CheckTrue(WithinTwoUlps(actual, piVal));

  z.Init(-one, -tiny);

  actual := CmplxArg(z);

  CheckTrue(WithinTwoUlps(actual, -piVal));
end;

// Independent Wolfram Engine 14.3 values: Floor[2^576 f[5/4 + I/2]].
const
  cExpRe = '31024f84544134f8577f4b35cb68dfb9b033ce4eebafd3512e0785a54ea08febb50f2eb2669a624f77b50962c91a672f24e130101d431ec889ab4e0eabfd46e55d831c92e2a4d0d2a';
  cExpIm = '1ac614aa78de09c983821897e5bc8922d967ef65a594f1bcc84d2e6db2944a3851bcd34f4396d1f4d860c58a396f4506528ab2ecf48d427c432e326f0e3411441530f90a33a527f43';
  cLnRe = '4c1f5ccd3c42f87ed64287d59b66f70c05b80999c08cdd48a021044e31b6fa22e9de49dbf3a47fcd43cfd728a93a0132a2ab4196e755937d6d92634a89826b60b911ee840cdf7c28';
  cLnIm = '6168ddad9df6fee03660b62a9b79ed84ceaef74c3ec530e6bd9639cacccd90ee3dde2380604c5029e1e4d35e646fdff543a851c58b87ce63252193852b98ce1256530fbb7463f8df';

procedure TBigCmplxMathTests.CheckExpLogReference(aFunc: TCmplxMathFunction;
  const aReHex, aImHex: String);
var p: Integer;
    x, y: TReal;
    z, actual, expected: TCmplx;
begin
  p := 128;
  while p <= 512 do begin
    x.Init(1.25, p);
    y.Init(0.5, p);
    z.Init(x, y);
    expected.Init(ReferenceReal(aReHex, p, 576), ReferenceReal(aImHex, p, 576));

    actual := aFunc(z);

    CheckEquals(p, actual.Re.BinDigitCount);
    CheckEquals(p, actual.Im.BinDigitCount);
    CheckTrue(CmplxWithinTwoUlps(actual, expected), IntToStr(p) + ' bits');

    p := p * 2;
  end;
end;

procedure TBigCmplxMathTests.TestExpReference;
begin
  CheckExpLogReference(CmplxExp, cExpRe, cExpIm);
end;

procedure TBigCmplxMathTests.TestLnReference;
begin
  CheckExpLogReference(CmplxLn, cLnRe, cLnIm);
end;

procedure TBigCmplxMathTests.TestExpAxes;
var zero, x: TReal;
    z, actual: TCmplx;
begin
  zero := TReal.Zero(256);
  z.Init(zero, zero);

  actual := CmplxExp(z);

  CheckTrue(actual.Re = TReal.One(256));
  CheckTrue(actual.Im.IsZeroQ);
  CheckEquals(256, actual.Re.BinDigitCount);
  CheckEquals(256, actual.Im.BinDigitCount);

  x.Init(-2, 256);
  z.Init(x, zero);

  actual := CmplxExp(z);

  CheckTrue(WithinTwoUlps(actual.Re, RealExp(x)));
  CheckTrue(actual.Im.IsZeroQ);
end;

procedure TBigCmplxMathTests.TestLnAxes;
var zero, one: TReal;
    z, actual: TCmplx;
begin
  zero := TReal.Zero(256);
  one := TReal.One(256);
  z.Init(one, zero);

  actual := CmplxLn(z);

  CheckTrue(actual.Re.IsZeroQ);
  CheckTrue(actual.Im.IsZeroQ);

  z.Init(-one, zero);

  actual := CmplxLn(z);

  CheckTrue(actual.Re.IsZeroQ);
  CheckTrue(WithinTwoUlps(actual.Im, EvalPi(256)));

  z.Init(zero, -one);

  actual := CmplxLn(z);

  CheckTrue(actual.Re.IsZeroQ);
  CheckTrue(WithinTwoUlps(actual.Im, -EvalPi(256).Mul2Exp(-1)));
end;

procedure TBigCmplxMathTests.TestExpLnMixedPrecision;
const functions: array [0..1] of TCmplxMathFunction = (CmplxExp, CmplxLn);
var i, j: Integer;
    x, y: TReal;
    z, uniform, actual, expected: TCmplx;
begin
  i := 0;
  while i < 2 do begin
    x.Init(1.25, 128 + i * 128);
    y.Init(0.5, 256 - i * 128);
    z.Init(x, y);
    uniform.Init(x.BinaryRoundTo(128), y.BinaryRoundTo(128));
    j := 0;
    while j < Length(functions) do begin
      expected := functions[j](uniform);

      actual := functions[j](z);

      CheckEquals(128, actual.Re.BinDigitCount);
      CheckEquals(128, actual.Im.BinDigitCount);
      CheckTrue(CmplxWithinTwoUlps(actual, expected));

      Inc(j);
    end;
    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestLnQuadrants;
var i: Integer;
    x, y, angle: TReal;
    z, actual: TCmplx;
begin
  i := 0;
  while i < 4 do begin
    x.Init(1.25, 256);
    y.Init(0.5, 256);
    angle := ReferenceReal(cLnIm, 256, 576);
    if (i = 1) or (i = 2) then begin
      x := -x;
      angle := EvalPi(256) - angle;
    end;
    if i >= 2 then begin
      y := -y;
      angle := -angle;
    end;
    z.Init(x, y);

    actual := CmplxLn(z);

    CheckTrue(WithinTwoUlps(actual.Re, ReferenceReal(cLnRe, 256, 576)));
    CheckTrue(WithinTwoUlps(actual.Im, angle));

    Inc(i);
  end;
end;

procedure TBigCmplxMathTests.TestLnCutSides;
var x, y, piVal, tolerance: TReal;
    z, upper, lower: TCmplx;
begin
  x := -TReal.One(256);
  y := TReal.One(256).Mul2Exp(-100);
  piVal := EvalPi(256);
  tolerance := TReal.One(256).Mul2Exp(-240);
  z.Init(x, y);

  upper := CmplxLn(z);
  z.Im := -y;
  lower := CmplxLn(z);

  CheckTrue(upper.Im.Signum > 0);
  CheckTrue(lower.Im.Signum < 0);
  CheckTrue((upper.Im - (piVal - y)).Abs < tolerance);
  CheckTrue((lower.Im + (piVal - y)).Abs < tolerance);
  CheckTrue(upper.Re = lower.Re);
end;

procedure TBigCmplxMathTests.TestExpTiny;
var x, tolerance: TReal;
    z, actual: TCmplx;
begin
  x := TReal.One(256).Mul2Exp(-100);
  tolerance := TReal.One(256).Mul2Exp(-240);
  z.Init(x, x);

  actual := CmplxExp(z);

  CheckTrue((actual.Re - (TReal.One(256) + x)).Abs < tolerance);
  CheckTrue((actual.Im - (x + x * x)).Abs < tolerance);
end;

procedure TBigCmplxMathTests.TestExpLarge;
var x, y, scale: TReal;
    z, actual: TCmplx;
begin
  x.Init(1000, 256);
  y.Init(0.5, 256);
  z.Init(x, y);

  actual := CmplxExp(z);
  scale := RealExp(x);

  CheckTrue(actual.Re.Exponent > 1000);
  CheckTrue(WithinTwoUlps(actual.Re / scale, RealCos(y)));
  CheckTrue(WithinTwoUlps(actual.Im / scale, RealSin(y)));
end;

procedure TBigCmplxMathTests.CmplxSqrt128;
var re, im: TReal;
    c: TCmplx;
    f: TArray<UInt64>;
begin
  re.Init(2, 128);
  im.Init(3, 128);
  c.Init(re, im);

  c := CmplxSqrt(c);

  f := GetFraction(c.Re);
  CheckEquals(2, Length(f));
  CheckEquals($d64a859b84a52d4a, f[1]);
  CheckEquals($555a54b216e46c07, f[0]);

  f := GetFraction(c.Im);
  CheckEquals(2, Length(f));
  CheckEquals($e55ec7a5ee26873f, f[1]);
  CheckEquals($a30d7c5f6e6aceae, f[0]);
end;

{$endregion}

initialization

  RegisterTest(TBigRealMathTests.Suite);
  RegisterTest(TBigCmplxMathTests.Suite);

end.
