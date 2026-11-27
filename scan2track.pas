unit scan2track;

{$include 'compileroptions.inc'}

interface

uses
  Classes, SysUtils, Types, Math, Graphics, GraphType, FPCanvas, FPImage, FPWritePNG, MTProcs,
  utils, inputscan, profiles, Filter, FilterIIRLPBessel, FilterIIRHPBessel, filter_rbj;

const
  CGradientDecodePasses = 100;
  CGradientEvalLearningRate = 0.3;
  CGradientDecodeLearningRate = 0.3;
  CRadiusLoopbackLowCutoffFreq = 150.0;
  CLowCutoffFreq = 20.0;

  CTimeFormat = 'nn:ss.zzz';
  CWavPrecision = 16;

type
  TDecodeParameters = record
    BlockSize, BlockCount, SamplesDone, DecodedTrackLength, DecodeMax: Integer;
    StartTime: QWord;
    Silent: Boolean;
    Lock: TSpinlock;
  end;

  TDecodeContext = record
    DecodeMax: Integer;
    DecodeBuf: TDoubleDynArray;
    SinCosLut: TSinCosDDynArray;
  end;

  TDecodeGeometry = record
    GrooveWidth: Double;
    LeftCvt, RightCvt, MinCvt: Double;
    PosMin, PosMax: Integer;
    TrackMin, TrackMax: Integer;
  end;

  TScan2Track = class;

  TSampleEvent = function(Sender: TScan2Track; Position, InvDecodePosition: TPointD; Percent, Speed: Double; Time: TTime; Finished: Boolean): Boolean of object;

  { TScan2Track }

  TScan2Track = class
  private
    FProfileRef: TProfile;
    FInputScan: TInputScan;

    FOutputWAVFileName: String;
    FOnSample: TSampleEvent;

    FSampleRate: Integer;
    FDecoderPrecision: Integer;
    FUseDenoiser: Boolean;

    FPointsPerRevolution: Integer;
    FRadiansPerRevolutionPoint: Double;

    FTrackSinCosLut: TSinCosDDynArray;
    FTrack: TPointDDynArray;
    FAudio: TDoubleDynArray;

    FRiaaFilters: array[0..2, Boolean{stereo right?}] of TRbjEqFilter;

    procedure InitRiaa;
    procedure FreeRiaa;
    function FilterRiaa(ASample: TPointD): TPointD;

    function GetAudioSampleCount: Integer;
    function GetAudio(ATrackIdx: Integer): TPointD;
    procedure SetAudio(ATrackIdx: Integer; const ASample: TPointD);

    function GetDecodeGeometry(radius, invRadius, prevInvRadius: Double; decodeMax: Integer; forceGrooveWidth: Boolean): TDecodeGeometry;
    procedure PrepareDecodeParameters(var AParams: TDecodeParameters; ADecodedTrackLength: Integer; ASilent: Boolean;
      ADecoderPrecision: Integer);
    procedure InitDecodeContext(var AContext: TDecodeContext; ADecodeMax: Integer);
    procedure FreeDecodeContext(var AContext: TDecodeContext);
    procedure DoDecodeBlock(AIndex: PtrInt; AData: Pointer; AItem: TMultiThreadProcItem);

    procedure GradientDecode(var radius: Double; gradientPasses: Integer; learningRate, angleSin, angleCos, grooveRadius: Double; decodeMax: Integer);
    function DecodeSample(var context: TDecodeContext; radius, invRadius, prevInvRadius, angleSin, angleCos: Double): TPointD;

    procedure EvalTrack;
    procedure DecodeAudio;
    procedure FilterAudio;
    procedure Denoise;
    procedure NormalizeAudio;
  public
    constructor Create(AProfileRef: TProfile; AScanFileName: String; ADefaultDPI: Integer = 2400; ASampleRate: Integer = 48000; ADecoderPrecision: Integer = 6);
    destructor Destroy; override;

    procedure LoadScan;
    procedure Process;
    procedure Save;

    property OnSample: TSampleEvent read FOnSample write FOnSample;
    property OutputWAVFileName: String read FOutputWAVFileName write FOutputWAVFileName;

    property ProfileRef: TProfile read FProfileRef;
    property InputScan: TInputScan read FInputScan;
    property SampleRate: Integer read FSampleRate;
    property DecoderPrecision: Integer read FDecoderPrecision;
    property PointsPerRevolution: Integer read FPointsPerRevolution;
    property RadiansPerRevolutionPoint: Double read FRadiansPerRevolutionPoint;
    property UseDenoiser: Boolean read FUseDenoiser write FUseDenoiser;
  end;

implementation

{ TScan2Track }

constructor TScan2Track.Create(AProfileRef: TProfile; AScanFileName: String; ADefaultDPI: Integer; ASampleRate: Integer; ADecoderPrecision: Integer);
begin
  FProfileRef := AProfileRef;
  FSampleRate := Max(8000, ASampleRate);
  FDecoderPrecision := EnsureRange(ADecoderPrecision, 0, 10);

  FUseDenoiser := False;

  FPointsPerRevolution := Round(FSampleRate / FProfileRef.RevolutionsPerSecond);
  FRadiansPerRevolutionPoint := -Pi * 2.0 / FPointsPerRevolution;

  FInputScan := TInputScan.Create(AProfileRef, 1.0, ADefaultDPI, False);
  FInputScan.ImageFileName := AScanFileName;

  InitRiaa;
end;

destructor TScan2Track.Destroy;
begin
  FreeRiaa;
  FInputScan.Free;

  inherited Destroy;
end;

procedure TScan2Track.InitRiaa;
var
  iFilter: Integer;
  stereoRight: Boolean;
begin
  for stereoRight := False to True do
  begin
    for iFilter := Low(FRiaaFilters) to High(FRiaaFilters) do
      FRiaaFilters[iFilter, stereoRight] := TRbjEqFilter.create(FSampleRate, 0);

    // coeffs from https://www.diyaudio.com/community/threads/phono-preamp-riaa-eq-using-iir-digital-filters.353387/post-7059733
    FRiaaFilters[0, stereoRight].CalcFilterCoeffs(kLowPass, 50.0, 0.5, 0.0, False);
    FRiaaFilters[1, stereoRight].CalcFilterCoeffs(kHighShelf, 1031.632, 0.467, 12.570, False);
    FRiaaFilters[2, stereoRight].CalcFilterCoeffs(kPeaking, 24369.418, 0.817, 1.645, False);
  end;
end;

procedure TScan2Track.FreeRiaa;
var
  iFilter: Integer;
  stereoRight: Boolean;
begin
  for iFilter := Low(FRiaaFilters) to High(FRiaaFilters) do
    for stereoRight := False to True do
      FRiaaFilters[iFilter, stereoRight].Free;
end;

function TScan2Track.FilterRiaa(ASample: TPointD): TPointD;
var
  iFilter: Integer;
begin
  Result := ASample;

  for iFilter := Low(FRiaaFilters) to High(FRiaaFilters) do
  begin
    Result.X := ASample.X - FRiaaFilters[iFilter, False].Process(Result.X);
    Result.Y := ASample.Y - FRiaaFilters[iFilter, True].Process(Result.Y);
  end;
end;

procedure TScan2Track.InitDecodeContext(var AContext: TDecodeContext; ADecodeMax: Integer);
begin
  AContext.DecodeMax := ADecodeMax;
  SetLength(AContext.DecodeBuf, Sqr((AContext.DecodeMax shl 1) + 1));
  BuildSinCosLUT(AContext.DecodeMax, AContext.SinCosLut, FRadiansPerRevolutionPoint * 0.5, FRadiansPerRevolutionPoint);
end;

procedure TScan2Track.FreeDecodeContext(var AContext: TDecodeContext);
begin
  SetLength(AContext.DecodeBuf, 0);
  SetLength(AContext.SinCosLut, 0);
end;

procedure TScan2Track.GradientDecode(var radius: Double; gradientPasses: Integer; learningRate, angleSin, angleCos,
  grooveRadius: Double; decodeMax: Integer);
var
  iPass, iSmp: Integer;
  px, py, cx, cy, gx, gy, gxAcc, gyAcc: Double;
  r, cvt: Double;
begin
  cx := FInputScan.Center.X;
  cy := FInputScan.Center.Y;

  cvt := grooveRadius * 0.5 / decodeMax;

  for iPass := 1 to gradientPasses do
  begin
    gxAcc := 0.0;
    gyAcc := 0.0;

    for iSmp := -decodeMax to decodeMax - 1 do
    begin
      r := radius + (iSmp + 0.5) * cvt;
      px := r * angleCos + cx;
      py := r * angleSin + cy;

      FInputScan.GetGradientsD_Work(FInputScan.Image, py, px, gy, gx);

      gxAcc += gx;
      gyAcc += gy;
    end;

    gxAcc /= (decodeMax shl 1) * High(Word);
    gyAcc /= (decodeMax shl 1) * High(Word);

    radius += (gyAcc * angleSin + gxAcc * angleCos) * learningRate * grooveRadius * 0.5;
  end;
end;

function TScan2Track.DecodeSample(var context: TDecodeContext; radius, invRadius, prevInvRadius, angleSin,
  angleCos: Double): TPointD;
var
  iSmp: Integer;
  r, px, py, cx, cy: Double;
  sample, weightAcc, radiusAcc: Double;
  geometry: TDecodeGeometry;
begin
  // init

  Result.X := 0.0;
  Result.Y := 0.0;
  cx := FInputScan.Center.X;
  cy := FInputScan.Center.Y;
  geometry := GetDecodeGeometry(radius, invRadius, prevInvRadius, context.DecodeMax, True);

  // ensure decoding is not OOB of image

  r := radius + context.DecodeMax * geometry.MinCvt;
  px := angleCos * r + cx;
  py := angleSin * r + cy;
  if not FInputScan.InRangePointD(py, px) then
    Exit;

  // predecode using gradient (mono part)

  GradientDecode(radius, CGradientDecodePasses, CGradientDecodeLearningRate, angleSin, angleCos, geometry.GrooveWidth, context.DecodeMax);

  // gather raw image samples

  weightAcc := 0.0;
  radiusAcc := 0.0;
  for iSmp := -context.DecodeMax to -1 do
  begin
    r := radius + (iSmp + 0.5) * geometry.MinCvt;
    px := angleCos * r + cx;
    py := angleSin * r + cy;

    sample := FInputScan.GetPointD_Final(FInputScan.ProcessedImage, py, px);

    weightAcc += sample;
    radiusAcc += sample * r;
  end;
  Result.Y := DivDef(radiusAcc, weightAcc, radius);

  weightAcc := 0.0;
  radiusAcc := 0.0;
  for iSmp := 0 to context.DecodeMax - 1 do
  begin
    r := radius + (iSmp + 0.5) * geometry.MinCvt;
    px := angleCos * r + cx;
    py := angleSin * r + cy;

    sample := FInputScan.GetPointD_Final(FInputScan.ProcessedImage, py, px);

    weightAcc += sample;
    radiusAcc += sample * r;
  end;
  Result.X := DivDef(radiusAcc, weightAcc, radius);
end;

procedure TScan2Track.EvalTrack;

  procedure StoreTrack(fsmp: TPointD; pos: Integer);
  begin
    while pos >= Length(FTrack) do
      SetLength(FTrack, Ceil(Length(FTrack) * cPhi) + 1);
    FTrack[pos] := fsmp;
  end;

var
  iSample, iLut, decodeMax: Integer;
  rOuter, sn, cs, instantPct, maxPct, grooveRadius, radius, invRadius, speed: Double;
  validSample: Boolean;
  evalTime: TTime;
  startTick: QWord;
  trackSample: TPointD;
  pxPos, invPxPos: TPointD;
  prevRadiuses: TPointDDynArray;
begin
  WriteLn('EvalTrack');

  // init

  startTick := GetTickCount64;
  trackSample.X := NaN;
  trackSample.Y := NaN;
  SetLength(FTrack, FSampleRate * 2);

  SetLength(prevRadiuses, FPointsPerRevolution);
  for iLut := 0 to High(prevRadiuses) do
  begin
    prevRadiuses[iLut].X := NaN;
    prevRadiuses[iLut].Y := NaN;
  end;

  grooveRadius := FProfileRef.RecordingGrooveWidth * 0.5 * FInputScan.DPI;
  decodeMax := 1 shl FDecoderPrecision;

  maxPct := 0.0;
  rOuter := FProfileRef.OuterSize * 0.5 * FInputScan.DPI;
  radius := FInputScan.SetDownRadius;
  invRadius := radius - FProfileRef.RecordingGrooveWidth * 0.5 * FInputScan.DPI;
  iSample := 0;
  iLut := 0;

  repeat
    // decode sample & advance radius using negative feedback

    cs := FTrackSinCosLut[iLut].Cos;
    sn := FTrackSinCosLut[iLut].Sin;

    GradientDecode(invRadius, 1, -CGradientEvalLearningRate, sn, cs, grooveRadius, decodeMax);

    if not IsNan(prevRadiuses[iLut].X) then
      invRadius := Max(radius - (prevRadiuses[iLut].X - radius), invRadius);

    GradientDecode(radius, 1, CGradientEvalLearningRate, sn, cs, grooveRadius, decodeMax);

    trackSample.X := radius;
    trackSample.Y := invRadius;
    StoreTrack(trackSample, iSample);

    // progression

    validSample :=
        InRange(radius, FInputScan.ConcentricGrooveRadius, rOuter) and
        InRange(invRadius, FInputScan.ConcentricGrooveRadius, rOuter) and
        (IsNan(prevRadiuses[iLut].X) or (prevRadiuses[iLut].X > radius)) and
        (IsNan(prevRadiuses[iLut].X) or (prevRadiuses[iLut].X > invRadius)) and
        (radius >= invRadius);

    if Assigned(FOnSample) then
    begin
      pxPos.X := cs * radius + FInputScan.Center.X;
      pxPos.Y := sn * radius + FInputScan.Center.Y;

      invPxPos.X := cs * invRadius + FInputScan.Center.X;
      invPxPos.Y := sn * invRadius + FInputScan.Center.Y;

      instantPct := (radius - FInputScan.ConcentricGrooveRadius) / (FInputScan.SetDownRadius - FInputScan.ConcentricGrooveRadius);
      instantPct := EnsureRange(1.0 - instantPct, 0.0, 1.0) * 100.0;
      maxPct := Max(maxPct, instantPct);

      evalTime := iSample / (FSampleRate * SecsPerDay);
      speed := DivDef(evalTime * MSecsPerDay, GetTickCount64 - startTick, 0.0);

      validSample := FOnSample(Self, pxPos, invPxPos, maxPct, speed, evalTime, not validSample) and validSample;
		end;

    // advance to next iteration

    prevRadiuses[iLut] := trackSample;

    Inc(iSample);
    Inc(iLut);
    if iLut >= FPointsPerRevolution then
      iLut := 0;

  until not validSample;

  SetLength(FTrack, iSample);
end;

function TScan2Track.GetAudioSampleCount: Integer;
begin
  Result := Length(FAudio);
  if not FProfileRef.Mono then
    Result := Result shr 1;
end;

function TScan2Track.GetAudio(ATrackIdx: Integer): TPointD;
begin
  Result.X := 0.0;
  Result.Y := 0.0;

  if FProfileRef.Mono then
  begin
    if ATrackIdx < Length(FAudio) then
    begin
      Result.X := FAudio[ATrackIdx];
      Result.Y := Result.X;
    end;
  end
  else
  begin
    if ATrackIdx * 2 < Length(FAudio) then
    begin
      Result.X := FAudio[ATrackIdx * 2 + 0];
      Result.Y := FAudio[ATrackIdx * 2 + 1];
    end;
  end;
end;

procedure TScan2Track.SetAudio(ATrackIdx: Integer; const ASample: TPointD);
begin
  if FProfileRef.Mono then
  begin
    if ATrackIdx < Length(FAudio) then
    begin
      FAudio[ATrackIdx] := GetMono(ASample);
    end;
  end
  else
  begin
    if ATrackIdx * 2 < Length(FAudio) then
    begin
      FAudio[ATrackIdx * 2 + 0] := ASample.X;
      FAudio[ATrackIdx * 2 + 1] := ASample.Y;
    end;
  end;
end;

function TScan2Track.GetDecodeGeometry(radius, invRadius, prevInvRadius: Double; decodeMax: Integer; forceGrooveWidth: Boolean): TDecodeGeometry;
var
  pxExtents: Double;
begin
  Result.PosMin := -decodeMax;
  Result.PosMax := decodeMax - 1;
  Result.GrooveWidth := FProfileRef.RecordingGrooveWidth * 0.5 * FInputScan.DPI;

  Result.RightCvt := Result.GrooveWidth / decodeMax;
  Result.TrackMin := Result.PosMin;
  if not IsNan(invRadius) then
  begin
    pxExtents := Max(0.0, radius - invRadius);
    if forceGrooveWidth then
      pxExtents := Min(pxExtents, Result.GrooveWidth);

    Result.RightCvt := pxExtents / decodeMax;
    if pxExtents <> 0.0 then
      Result.TrackMin := round(Result.GrooveWidth / pxExtents * Result.PosMin);
  end;

  Result.LeftCvt := Result.RightCvt;
  Result.TrackMax := Result.PosMax;
  if not IsNan(prevInvRadius) then
  begin
    pxExtents := Max(0.0, prevInvRadius - radius);
    if forceGrooveWidth then
      pxExtents := Min(pxExtents, Result.GrooveWidth);

    Result.LeftCvt := pxExtents / decodeMax;
    if pxExtents <> 0.0 then
      Result.TrackMax := round(Result.GrooveWidth / pxExtents * Result.PosMax);
  end;

  Result.MinCvt := Min(Result.LeftCvt, Result.RightCvt);
end;

procedure TScan2Track.PrepareDecodeParameters(var AParams: TDecodeParameters; ADecodedTrackLength: Integer;
  ASilent: Boolean; ADecoderPrecision: Integer);
begin
  SetLength(FAudio, ADecodedTrackLength * IfThen(FProfileRef.Mono, 1, 2));
  AParams.DecodedTrackLength := ADecodedTrackLength;
  AParams.DecodeMax := 1 shl ADecoderPrecision;
  AParams.BlockSize := FSampleRate div 10;
  AParams.BlockCount := (ADecodedTrackLength - 1) div AParams.BlockSize + 1;
  AParams.Silent := ASilent;
  AParams.StartTime := GetTickCount64;
  AParams.SamplesDone := 0;
  SpinLeave(@AParams.Lock);
end;

procedure TScan2Track.DoDecodeBlock(AIndex: PtrInt; AData: Pointer; AItem: TMultiThreadProcItem);
var
  params: ^TDecodeParameters absolute AData;
  iTrack, trackStart, trackEnd: Integer;
  prevInvRadius: Double;
  sample: TPointD;
  context: TDecodeContext;
  sncs: ^TSinCosD;
begin
  if not InRange(AIndex, 0, params^.BlockCount - 1) then
    Exit;

  InitDecodeContext(context, params^.DecodeMax);
  try
    trackStart := AIndex * params^.BlockSize;
    trackEnd := Min((AIndex + 1) * params^.BlockSize - 1, params^.DecodedTrackLength - 1);

    for iTrack := trackStart to trackEnd do
    begin
      sncs := @FTrackSinCosLut[iTrack mod FPointsPerRevolution];
      prevInvRadius := NaN;
      if iTrack >= FPointsPerRevolution then
        prevInvRadius := FTrack[iTrack - FPointsPerRevolution].Y;
      sample := DecodeSample(context, FTrack[iTrack].X, FTrack[iTrack].Y, prevInvRadius, sncs^.Sin, sncs^.Cos);
      SetAudio(iTrack, sample);
    end;

    if not params^.Silent then
    begin
      SpinEnter(@params^.Lock);
      try
        params^.SamplesDone += trackEnd - trackStart + 1;
        Write(FormatDateTime(CTimeFormat, params^.SamplesDone / (FSampleRate * SecsPerDay)), ' / ',
              FormatDateTime(CTimeFormat, params^.DecodedTrackLength / (FSampleRate * SecsPerDay)), ',',
              DivDef(params^.SamplesDone / FSampleRate, (GetTickCount64 - params^.StartTime) * 0.001, 0.0):6:3, 'x',
              #13);
      finally
        SpinLeave(@params^.Lock);
      end;
    end;
  finally
    FreeDecodeContext(context);
  end;
end;

procedure TScan2Track.DecodeAudio;
var
  params: TDecodeParameters;
begin
  WriteLn('DecodeAudio');

  PrepareDecodeParameters(params, Length(FTrack), False, FDecoderPrecision);
  ProcThreadPool.DoParallel(@DoDecodeBlock, 0, params.BlockCount - 1, @params);
  WriteLn;
end;

procedure TScan2Track.FilterAudio;

  function FilterAndStuff(AFilter: TFilter; ASample: Double; ASampleIdx: Integer): Double;
  var
    iFilterStuffing: Integer;
  begin
    if ASampleIdx = 0 then
      for iFilterStuffing := 1 to FSampleRate do
        AFilter.FilterFilter(ASample);

    Result := AFilter.FilterFilter(ASample);
  end;

var
  iSample: Integer;
  sample: TPointD;
  fltSampleL, fltSampleR: TFilterIIRHPBessel;
begin
  WriteLn('FilterAudio');

  fltSampleL := TFilterIIRHPBessel.Create(nil);
  fltSampleR := TFilterIIRHPBessel.Create(nil);
  try
    fltSampleL.FreqCut1 := CLowCutoffFreq;
    fltSampleL.SampleRate := FSampleRate;
    fltSampleL.Order := 4;
    fltSampleR.FreqCut1 := CLowCutoffFreq;
    fltSampleR.SampleRate := FSampleRate;
    fltSampleR.Order := 4;

    for iSample := 0 to GetAudioSampleCount - 1 do
    begin
      sample := GetAudio(iSample);

      sample.X := FilterAndStuff(fltSampleL, sample.X, iSample);
      sample.Y := FilterAndStuff(fltSampleR, sample.Y, iSample);

      sample := FilterRiaa(sample);

      SetAudio(iSample, sample);
    end;
  finally
    fltSampleL.Free;
    fltSampleR.Free;
  end;
end;

procedure TScan2Track.Denoise;
var
  iBlk, iSmp, sz, cnt, depth: Integer;
  blockL, blockR, noiseL, noiseR: TDoubleDynArray;
  smp: TPointD;
begin
  WriteLn('Denoise');

  sz := FPointsPerRevolution;
  depth := Floor(Log2(sz));

  SetLength(blockL, sz);
  SetLength(blockR, sz);
  SetLength(noiseL, sz);
  SetLength(noiseR, sz);

  for iSmp := 0 to sz - 1 do
  begin
    smp := GetAudio(iSmp);
    noiseL[iSmp]:= smp.X;
    noiseR[iSmp]:= smp.Y;
  end;
  specialize WaveletGS<Double, PDouble>(@noiseL[0], @noiseL[0], sz, depth);
  specialize WaveletGS<Double, PDouble>(@noiseR[0], @noiseR[0], sz, depth);

  cnt := (GetAudioSampleCount - 1) div sz + 1;

  for iBlk := 0 to cnt - 1 do
  begin
    for iSmp := 0 to sz - 1 do
    begin
      smp := GetAudio(iBlk * sz + iSmp);
      blockL[iSmp]:= smp.X;
      blockR[iSmp]:= smp.Y;
    end;
    specialize WaveletGS<Double, PDouble>(@blockL[0], @blockL[0], sz, depth);
    specialize WaveletGS<Double, PDouble>(@blockR[0], @blockR[0], sz, depth);

    for iSmp := 0 to sz - 1 do
    begin
      blockL[iSmp] := Sign(blockL[iSmp]) * Max(0.0, Abs(blockL[iSmp]) - Abs(noiseL[iSmp]));
      blockR[iSmp] := Sign(blockR[iSmp]) * Max(0.0, Abs(blockR[iSmp]) - Abs(noiseR[iSmp]));
    end;

    specialize DeWaveletGS<Double, PDouble>(@blockL[0], @blockL[0], sz, depth);
    specialize DeWaveletGS<Double, PDouble>(@blockR[0], @blockR[0], sz, depth);
    for iSmp := 0 to sz - 1 do
    begin
      smp.X := blockL[iSmp];
      smp.Y := blockR[iSmp];
      SetAudio(iBlk * sz + iSmp, smp);
    end;
  end;
end;

procedure TScan2Track.NormalizeAudio;
var
  iAudio: Integer;
  maxSample: Double;
begin
  WriteLn('NormalizeAudio');

  maxSample := -Infinity;
  for iAudio := 0 to High(FAudio) do
    maxSample := Max(maxSample, Abs(FAudio[iAudio]));
  maxSample := DivDef(1.0, maxSample, 1.0);
  for iAudio := 0 to High(FAudio) do
    FAudio[iAudio] *= maxSample;
end;

procedure TScan2Track.Process;
begin
  EvalTrack;
  DecodeAudio;
  FilterAudio;
  if FUseDenoiser then Denoise;
  NormalizeAudio;
end;

procedure TScan2Track.Save;
var
  channels: Integer;
begin
  WriteLn('Saving ', FOutputWAVFileName);

  channels := IfThen(FProfileRef.Mono, 1, 2);

  CreateWAV(channels, CWavPrecision, FSampleRate, FOutputWAVFileName, FAudio);

  WriteLn('Done!');
end;

procedure TScan2Track.LoadScan;
begin
  WriteLn('LoadScan');

  FInputScan.LoadImage;
  FInputScan.FindTrack(False, FSampleRate);

  BuildSinCosLUT(FPointsPerRevolution, FTrackSinCosLut, FInputScan.GrooveStartAngle, -2.0 * Pi);
end;

end.

