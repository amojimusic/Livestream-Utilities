Livestream {



	classvar kickName = \kick;
	classvar snareName = \snare;
	classvar bassName = \bass;
	classvar synthName = \synth;
	classvar hatName = \hat;
	classvar reverbName = \reverb;
	classvar delayName = \delay;
	classvar init = false;
	classvar reverbBus = \bus;
	classvar delayBus = \bus;
	classvar sig = \sig;




	*boot {
		Server.local.waitForBoot;
	}

	*clear {
		kickName = \kick;
		snareName = \snare;
		bassName = \bass;
		synthName = \synth;
		hatName = \hat;
		reverbName = \reverb;
		delayName = \delay;
		if(init == false){
			init = false;
		};
		reverbBus = \bus;
		delayBus = \bus;
	}

	*init {


		init = true;
		this.boot;
		reverbBus = Bus.audio(Server.local, 2);
		delayBus = Bus.audio(Server.local, 2);



		(SynthDef.new(hatName, {
			var env, sig, noise;
			env = Env.perc(\atk.kr(0.001), \dec.kr(0.5), \amp.kr(1), \curve.kr(-4)).kr(2);
			noise = RHPF.ar(WhiteNoise.ar(\nmul.kr(1)), 8000, 0.6);
			sig = [Pulse.ar(280 + SinOsc.ar(800, 0, 4) + (LocalIn.ar * 70 * \nmul.kr) + (noise * 15), 0.5, \mul.kr(1)), Pulse.ar(284.5 + SinOsc.ar(301, 0, 12) + (LocalIn.ar * 90 * \nmul.kr) + (noise * 15), 0.5, \mul.kr)].sum;
			sig.blend(noise, 0.2);
			LocalOut.ar(sig);
			sig = RHPF.ar(sig, \hp.kr(4900), \q.kr(1));
			sig = HPF.ar(sig, 11000).blend(sig, 0.27);
			sig = sig.blend(sig.softclip, 0.5);
			sig = FreeVerb.ar(sig, 0.1, 0.3, 0.5);
			sig = sig * env;

			sig = Pan2.ar(sig, \pan.kr(0));
			sig = sig * 0.5;
			sig = Clip.ar(sig, -0.5, 0.5);
			Out.ar(\out.kr(0), sig);
		}).add;
		);

		SynthDef.new(kickName, {
			var env, sig;
			env = Env.perc(\atk.kr(0.01), \dec.kr(0.1), \amp.kr(1), \curve.kr(-4)).kr(2);
			sig = SinOsc.ar(\freq.kr(10) + (env * 100), 0, \mul.kr(1));
			sig = Pan2.ar(sig * env, \pan.kr(0));
			sig = sig * 0.5;
			sig = Clip.ar(sig, -0.5, 0.5);
			Out.ar(\out.kr(0), sig);
		}).add;

		SynthDef.new(snareName, {
			var env, sig, noise;
			noise = WhiteNoise.ar(\nmul.kr(1));
			env = Env.perc(\atk.kr(0.01), \dec.kr(0.1), \amp.kr(1), \curve.kr(-4)).kr(2);
			sig = SinOsc.ar(\freq.kr(350) + (env * 100) + (noise * 1000), 0, \mul.kr(1));
			sig = Pan2.ar(sig * env, \pan.kr(0));
			sig = sig * 0.5;
			sig = Clip.ar(sig, -0.5, 0.5);
			Out.ar(\out.kr(0), sig);
		}).add;

		SynthDef.new(bassName, {
			var env, sig;
			env = Env.perc(\atk.kr(0.01), \dec.kr(1), \amp.kr(1), \curve.kr(-4)).kr(2);
			sig = Saw.ar(\freq.kr(440), \mul.kr(1));
			sig = sig * env;
			sig = Pan2.ar(sig, \pan.kr(0));
			sig = sig * 0.5;
			sig = Clip.ar(sig, -0.5, 0.5);
			Out.ar(\out.kr(0), sig);
		}).add;

		SynthDef.new(synthName, {
			var env, sig;
			env = Env.perc(\atk.kr(0.01), \dec.kr(1), \amp.kr(1), \curve.kr(-4)).kr(2);
			sig = Saw.ar(\freq.kr(440), \mul.kr(1));
			sig = sig * env;
			sig = Pan2.ar(sig, \pan.kr(0));
			sig = sig * 0.5;
			sig = Clip.ar(sig, -0.5, 0.5);
			Out.ar(\out.kr(0), sig);
		}).add;

		Ndef(reverbName, {
			var in;
			in = In.ar(reverbBus, 2);
			in = FreeVerb.ar(in, \mix.kr(0.5), \room.kr(0.5), \damp.kr(0.5));
			in = Clip.ar(in, -0.5, 0.5);
		});

		Ndef(delayName, {
			var in, del;
			in = In.ar(delayBus, 2);
			del = DelayN.ar(in, \del.kr(1), \del.kr);
			in = in.blend(del, \mix.kr(0.5).clip2(0.99));
			del = DelayN.ar(in, \del.kr(1), \del.kr);
			in = in.blend(del, \mix.kr(0.5).clip2(0.99) * 0.5);
			del = DelayN.ar(in, \del.kr(1), \del.kr);
			in = in.blend(del, \mix.kr(0.5).clip2(0.99) * 0.25);
			del = DelayN.ar(in, \del.kr(1), \del.kr);
			in = in.blend(del, \mix.kr(0.5).clip2(0.99) * 0.125);
			in = Clip.ar(in, -0.5, 0.5);



		});
	}

	*nInit {
		if(init == false){
			this.init();
		};
	}

	*hatName {
		^hatName;
	}

	*hatName_ {arg name;
		hatName = name;
		this.init;
		^hatName;
	}

	*kickName_ {arg name;
		kickName = name;
		this.init;
		^kickName;
	}

	*kickName {
		^kickName;
	}

	*snareName_ {arg name;
		snareName = name;
		this.init;
		^snareName;
	}

	*snareName {
		^snareName;
	}

	*bassName_ {arg name;
		bassName = name;
		this.init;
		^bassName;
	}

	*bassName {
		^bassName;
	}

	*synthName_ {arg name;
		synthName = name;
		this.init;
		^synthName;
	}

	*synthName {
		^synthName
	}

	*hat {
		this.nInit;
		^hatName;
	}

	*snare {
		this.nInit;
		^snareName;
	}

	*kick {
		this.nInit;
		^kickName;
	}

	*bass {
		this.nInit;
		^bassName;
	}

	*synth {
		this.nInit;
		^synthName;
	}

	*playHat {
		this.nInit;
		Synth(hatName);
	}

	*playKick {
		Synth(kickName);
	}

	*playSnare{
		this.nInit;
		Synth(snareName);
	}

	*playBass{arg freq = 440;
		this.nInit;
		Synth(bassName, [\freq, freq]);
	}

	*playSynth{arg freq = 440;
		this.nInit;
		Synth(synthName, [\freq, freq]);
	}

	*hatDef {arg func = {
		var env, sig, noise;
		env = Env.perc(\atk.kr(0.001), \dec.kr(0.5), \amp.kr(1), \curve.kr(-4)).kr(2);
		noise = RHPF.ar(WhiteNoise.ar(\nmul.kr(1)), 8000, 0.6);
		sig = [Pulse.ar(280 + SinOsc.ar(800, 0, 4) + (LocalIn.ar * 70 * \nmul.kr) + (noise * 15), 0.5, \mul.kr(1)), Pulse.ar(284.5 + SinOsc.ar(301, 0, 12) + (LocalIn.ar * 90 * \nmul.kr) + (noise * 15), 0.5, \mul.kr)].sum;
		sig.blend(noise, 0.2);
		LocalOut.ar(sig);
		sig = RHPF.ar(sig, \hp.kr(4900), \q.kr(1));
		sig = HPF.ar(sig, 11000).blend(sig, 0.27);
		sig = sig.blend(sig.softclip, 0.5);
		sig = FreeVerb.ar(sig, 0.1, 0.3, 0.5);
		sig = sig * env;

		sig = Pan2.ar(sig, \pan.kr(0));
		sig = sig * 0.5;
		sig = Clip.ar(sig, -0.5, 0.5);
		Out.ar(\out.kr(0), sig);
	};
	this.nInit;
	SynthDef.new(\hatName, func);
	}

	*kickDef {arg func = {
		var env, sig;
		env = Env.perc(\atk.kr(0.01), \dec.kr(0.1), \amp.kr(1), \curve.kr(-4)).kr(2);
		sig = SinOsc.ar(\freq.kr(10) + (env * 100), 0, \mul.kr(1));
		sig = Pan2.ar(sig * env, \pan.kr(0));
		sig = sig * 0.5;
		sig = Clip.ar(sig, -0.5, 0.5);
		Out.ar(\out.kr(0), sig);
	};
	this.nInit;
	SynthDef.new(kickName, func).add;
	}

	*snareDef {arg func = {
		var env, sig, noise;
		noise = WhiteNoise.ar(\nmul.kr(1));
		env = Env.perc(\atk.kr(0.01), \dec.kr(0.1), \amp.kr(1), \curve.kr(-4)).kr(2);
		sig = SinOsc.ar(\freq.kr(350) + (env * 100) + (noise * 1000), 0, \mul.kr(1));
		sig = Pan2.ar(sig * env, \pan.kr(0));
		sig = sig * 0.5;
		sig = Clip.ar(sig, -0.5, 0.5);
		Out.ar(\out.kr(0), sig);
	};
	this.nInit;
	SynthDef.new(snareName, func).add;
	}

	*bassDef {arg func = {
		var env, sig;
		env = Env.perc(\atk.kr(0.01), \dec.kr(1), \amp.kr(1), \curve.kr(-4)).kr(2);
		sig = Saw.ar(\freq.kr(440), \mul.kr(1));
		sig = sig * env;
		sig = Pan2.ar(sig, \pan.kr(0));
		sig = sig * 0.5;
		sig = Clip.ar(sig, -0.5, 0.5);
		Out.ar(\out.kr(0), sig);
	};
	this.nInit;
	SynthDef.new(bassName, func).add;
	}

	*synthDef {arg func = {
		var env, sig;
		env = Env.perc(\atk.kr(0.01), \dec.kr(1), \amp.kr(1), \curve.kr(-4)).kr(2);
		sig = Saw.ar(\freq.kr(440), \mul.kr(1));
		sig = sig * env;
		sig = Pan2.ar(sig, \pan.kr(0));
		sig = sig * 0.5;
		sig = Clip.ar(sig, -0.5, 0.5);
		Out.ar(\out.kr(0), sig);
	};
	this.nInit;
	SynthDef.new(synthName, func).add;
	}

	*reverbName {
		^reverbName;
	}

	*reverb {
		this.nInit;
		^reverbName;
	}

	*playReverb {
		this.nInit;
		Ndef(reverbName).play;
	}

	*reverbBus {
		^reverbBus
	}

	*reverbBus_ {arg bus;
		reverbBus = bus;
	}

	*reverbDef {arg func;
		Ndef(reverbName, func);
	}

	*delayName {
		^delayName;
	}

	*delay {
		this.nInit;
		^delayName;
	}

	*playDelay {
		this.nInit;
		Ndef(delayName).play;
	}

	*delayBus {
		^delayBus
	}

	*delayBus_ {arg bus;
		delayBus = bus;
	}

	*delayDef {arg func;
		Ndef(delayName, func);
	}

}

Livestream34 : Livestream {

	*play{
		this.define;

		(~pat = {
			~tonic = [60, 59, 58, 61, 62].choose;
			~di = 12/19;

			~tuning = [~tonic, ~tonic + ~di, ~tonic + (~di * 2), ~tonic + (~di * 3), ~tonic + (~di * 4), ~tonic + (~di * 5), ~tonic + (~di * 6), ~tonic + (~di * 7), ~tonic + (~di * 8), ~tonic + (~di * 9), ~tonic + (~di * 10), ~tonic + (~di * 11), ~tonic + (~di * 12), ~tonic + (~di * 13), ~tonic + (~di * 14), ~tonic + (~di * 15), ~tonic + (~di * 16), ~tonic + (~di * 17), ~tonic + (~di * 18)].midicps;

			~scale = [~tuning[0], ~tuning[3], ~tuning[6], ~tuning[8], ~tuning[11], ~tuning[12], ~tuning[17]];

			~fr = rrand(0.8, 1.8);
			~tr = rrand(0.55, 1.3);

			Livestream.delayDef({
				var in, del;
				in = In.ar(Livestream.delayBus, 2);
				del = DelayN.ar(in, 0.25 * ~tr, 0.125 * ~tr);
				in = in.blend(del, 0.2);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.16);
				del = DelayN.ar(in, 0.25 * ~tr, 0.125 * ~tr);
				in = in.blend(del, 0.12);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.08);
				del = DelayN.ar(in, 0.5 * ~tr, 0.5 * ~tr);
				in = in.blend(del, 0.08);
				del = DelayN.ar(in, 0.5 * ~tr, 0.5 * ~tr);
				in = in.blend(del, 0.08);
				in = FreeVerb.ar(in, 0.1, 0.2, 1);
			});

			Pdef(\drums, Pbind(
				\instrument, Pseq([Curt.kick1, Curt.hat1, Curt.kick1, Curt.any, Livestream.snare, Curt.any, Curt.any], inf),
				\dur, Prand([Pseq([1], 3), Pseq([0.5], 6), Pseq([0.5, 0.25, 0.25, 0.75, 0.125, 0.125, 0.25, 0.25, 0.25, 0.125, 0.125], 2)], inf) * ~tr * [0.25, 0.5, 1].choose,
				\freq, Prand(~scale, inf) * Prand([0.05, 0.01, 0.1, 0.2, 0.5, 1, 2], inf) * ~fr,
				\amp, rrand(0.8, 1.1),
				\mul, Pwhite(0.05, 0.15, inf) * 0.3,
				\atk, Pwhite(0.0000001, 0.01),
				\dec, Pwhite(rrand(0.02, 0.03), rrand(0.1, 0.25), inf),
				\curve, rrand(-10.0, 10.0),
				\pan, Pwhite(-0.3, 0.3, inf),
				\in, Pwhite(0.0, 300.0, inf) * [0.5, 1, 2, 4, 8].choose,
				\out, Pseq([0, 0, 0, Livestream.delayBus, 0, Livestream.reverbBus, 0, 0, Prand([0, Livestream.delayBus], Prand([1, 2, 3, 4, 5], 1)), 0], inf)
			));

			Pdef(\chords, Pbind(
				\instrument, \synth,
				\dur, 4 * ~tr,
				\atk, 3 * ~tr,
				\dec, 2.5 * ~tr,
				\amp, 0.1,
				\mul, 0.06,
				\lp, 2700,
				\lq, 0.75,
				\hp, 800,
				\hq, 0.4,
				\pan, Pwhite(-0.2, 0.2, inf),
				\freq, Prand([[~scale[0], ~scale[2], ~scale[4]], [~scale[0], ~scale[2], ~scale[4]], [~scale[1], ~scale[3], ~scale[5]], [~scale[2], ~scale[4], ~scale[6]], [~scale[0], ~scale[1], ~scale[6]], [~scale[3], ~scale[1], ~scale[5]]], inf) * Prand([1, 2, 4], inf) * ~fr,
				\out, Livestream.reverbBus
			));

			(Pdef(\bass, Pbind(
				\instrument, \synth,
				\dur, Pseq([[Pseq([0.25], 8), Pseq([0.5], 4), Pseq([1], 2), 2].choose, [Pseq([0.25], 4), Pseq([0.5], 2), 1].choose, 1, 0.5, 0.5, 0.5, 0.25, 0.25], inf) * 2 * ~tr,
				\atk, rrand(0.05, 0.15),
				\dec, 1.3 * 2,
				\amp, 0.4,
				\mul, 0.3,
				\freq, Pseq([~scale[0], ~scale[0], ~scale[3], ~scale[1], ~scale[2], Prand(~scale, 2)], inf) * Prand([0.125, 0.125 * 0.5, 0.125 * 0.5, 0.125, 0.125, 0.125, 0.25, 0.25, 0.125, 0.125, 0.125], inf) * ~fr,
				\lp, Pwhite(200, 1000),
				\lq, Pwhite(0.8, 1.0, inf),
				\hp, 2,
				\pan, Pwhite(-0.1, 0.1, inf),
				\out, Prand([0, Livestream.delayBus, 0, Livestream.reverbBus, 0, 0, 0], inf)
			)));




		});

		Task({ loop{

			~pat.();
			wait([16, 32, 64].choose * ~tr);
		}}).play;



		Task({
			wait(7);

			Livestream.playReverb;



			Pdef(\drums).play;
			Pdef(\chords).play;
			Pdef(\bass).play;

		}).play;


	}

	*stop {
		Pdef(\drums).stop;
		Pdef(\chords).stop;
		Pdef(\bass).stop;
	}

	*define{

		Livestream.nInit;
		Task({
			wait(5);
			Curt.init;
			SynthDef.new(\synth, {
				var sig, env;
				sig = GeneRand.ar(\freq.kr(440) + (LocalIn.ar * 10)) * \mul.kr(1);
				env = Env.perc(\atk.kr(0.01), \dec.kr(1), \amp.kr(1), \curve.kr(-4.0)).kr(2);
				sig = sig * env;
				sig = RLPF.ar(sig, \lp.kr(3000), \lq.kr(1));
				sig = RHPF.ar(sig, \hp.kr(100), \hq.kr(1));
				LocalOut.ar(sig);

				sig = Pan2.ar(sig, \pan.kr(0));
				sig = Clip.ar(sig, -0.5, 0.5);
				Out.ar(\out.kr(0), sig);
			}).add;

			Livestream.reverbDef({
				var in, del;
				in = In.ar(Livestream.reverbBus, 2);
				in = FreeVerb.ar(in, 0.8, 0.8, 0.9);
				del = DelayN.ar(in, 0.25 * ~tr, 0.125 * ~tr);
				in = in.blend(del, 0.2);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.16);
				del = DelayN.ar(in, 0.25 * ~tr, 0.125 * ~tr);
				in = in.blend(del, 0.12);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.08);
				del = DelayN.ar(in, 0.5 * ~tr, 0.5 * ~tr);
				in = in.blend(del, 0.08);
				del = DelayN.ar(in, 0.5 * ~tr, 0.5 * ~tr);
				in = in.blend(del, 0.08);
				in = FreeVerb.ar(in, 0.1, 0.2, 1);
			});
		}).play;
	}

	*pat {
		~pat.();
	}

}

Livestream33 : Livestream {

	*createBuses {

		(
			this.nInit;
			Curt.init;
			~kickBus = Bus.audio(Server.local, 2);
			~bassBus = Bus.audio(Server.local, 2);
			~snareBus = Bus.audio(Server.local, 2);
			~synthBus = Bus.audio(Server.local, 2);
		);
	}

	*defFuncs {
		(~osc = {
			(OSCdef(\bassSig, {
				arg sig;
				~bassSig = sig[3];
			}, '/bassSig'));

			(OSCdef(\bassAmp, {
				arg amp;
				~bassAmp = amp[3];
			}, '/bassAmp'));

			(OSCdef(\bassFreq, {
				arg freq;
				~bassFreq = freq[3];
			}, '/bassFreq' ));

			(OSCdef(\bassEnv, {
				arg env;
				~bassEnv = env[3];
			}, '/bassEnv'));

			(OSCdef(\synthSig, {
				arg sig;
				~synthSig = sig[3];
			}, '/synthSig'));

			(OSCdef(\synthAmp, {
				arg amp;
				~synthAmp = amp[3];
			}, '/synthAmp'));

			(OSCdef(\synthFreq, {
				arg freq;
				~synthFreq = freq[3];
			}, '/synthFreq' ));

			(OSCdef(\synthEnv, {
				arg env;
				~synthEnv = env[3];
			}, '/synthEnv'));

			(OSCdef(\kickSig, {
				arg sig;
				~kickSig = sig[3];
			}, '/kickSig'));

			(OSCdef(\kickAmp, {
				arg amp;
				~kickAmp = amp[3];
			}, '/kickAmp'));

			(OSCdef(\kickEnv, {
				arg env;
				~kickEnv = env[3];
			}, '/kickEnv'));

			(OSCdef(\snareSig, {
				arg sig;
				~snareSig = sig[3];
			}, '/snareSig'));

			(OSCdef(\snareAmp, {
				arg amp;
				~snareAmp = amp[3];
			}, '/snareAmp'));

			(OSCdef(\snareEnv, {
				arg env;
				~snareEnv = env[3];
			}, '/snareEnv'));
		};

		);

		(~sec1 = {

			(SynthDef.new(\bass, {
				var env, mod, sig, freq, amp, send;
				send = Impulse.ar(20);
				env = EnvGen.kr(Env([0, \amp.kr(1), 0], [\atk.kr(0.01), \dec.kr(0.5)]), doneAction: 2);
				freq = \freq.kr(440);
				amp = \amp.kr;
				mod = SinOsc.ar(\freq.kr(440) * \r.kr(0.25), 0, \mmul.kr(1)) * env;
				sig = SinOsc.ar(\freq.kr + (mod * 15), 0, \mul.kr(1));
				sig = sig.blend(Pulse.ar(\freq.kr + (mod * 0.125) * 0.5, (0.4 + (mod * 0.00001)).clip2(0.99), \mul.kr), 0.15);
				sig = sig.blend(Saw.ar(\freq.kr + (mod * 0.1) * [0.5, 1], \mul.kr).sum, 0.15);
				sig = RLPF.ar(sig, \lp.kr(1000) + (LFNoise2.ar(LFNoise2.ar(0.4, 0.5).abs, 3000).abs), \lq.kr(1));
				sig = sig * env;
				sig = sig * 0.5;
				sig = Pan2.ar(sig, \pan.kr(0));
				sig = Clip.ar(sig, -0.5, 0.5);
				SendReply.ar(send, '/bassFreq', freq);
				SendReply.ar(send, '/bassAmp', amp);
				SendReply.ar(send, '/bassEnv', env);
				SendReply.ar(send, '/bassSig', sig.abs);
				Out.ar(\out.kr(0), sig);
			}).add;
			);

			(SynthDef.new(\kick, {
				var env, sig, amp, send;
				send = Impulse.ar(20);
				env = EnvGen.kr(Env([0, \amp.kr(1), 0.45, 0], [\atk.kr, \dec.kr(0.1), 0.02], [4, -1, -4]), doneAction: 2);
				amp = \amp.kr;
				sig = SinOsc.ar([10, 5] + (env * [70, 80]) + (LocalIn.ar * 550), 0, \mul.kr(1)).sum * 0.625;
				sig = sig.blend(SinOsc.ar(20 + (env * 100), 0, \mul.kr), 0.2) * env;
				sig = Clip.ar(sig, env.neg * 1.95, env * 1.95) * env;

				sig = Pan2.ar(sig, \pan.kr(0));
				sig = sig * 0.36;
				sig = RLPF.ar(sig, 30 + (env * 370), 0.235) * 0.9;
				LocalOut.ar(sig.sum);
				sig = Clip.ar(sig, -0.5, 0.5);
				SendReply.ar(send, '/kickAmp', amp);
				SendReply.ar(send, '/kickSig', sig.abs);
				SendReply.ar(send, '/kickEnv', env);
				Out.ar(\out.kr(0), sig);
			}).add;
			);

			(SynthDef.new(\synth, {
				var env, mod, sig, amp, freq, send;
				env = EnvGen.kr(Env([0, \amp.kr(1), 0], [\atk.kr(0.1), \dec.kr(1)]), doneAction: 2);
				freq = \freq.kr(440);
				amp = \amp.kr;
				send = Impulse.ar(20);
				mod = Generate.ar(0, 0.2, 0.9, 0.6, -0.1, -0.4, -1, -0.5, -0.2, 0, freq * \r.kr(1.5)) * \mmul.kr(1);
				sig = Generate.ar(0, 0.3, 1, 0.2, -0.5, -1, -1, -0.4, -0.2, 0, [freq, freq * 0.5] + (mod * 10)).sum * 0.7 * \mul.kr(1);
				sig = sig * env;
				sig = Pan2.ar(sig, \pan.kr(0));
				sig = Clip.ar(sig * 0.3, -0.5, 0.5);
				SendReply.ar(send, '/synthAmp', amp);
				SendReply.ar(send, '/synthFreq', freq);
				SendReply.ar(send, '/synthSig', sig.abs);
				SendReply.ar(send, '/synthEnv', env);
				Out.ar(\out.kr(0), sig);
			}).add;
			);

			(SynthDef.new(\snare, {
				var env, sig, amp, send;
				send = Impulse.ar(20);
				env = EnvGen.kr(Env([0, \amp.kr(1), 0.4, 0], [\atk.kr, \dec.kr(0.1) * LFNoise2.ar(0.2, 1.65).abs, 1.5], [4, -5.5, -4]), doneAction: 2);
				amp = \amp.kr;
				sig = SinOsc.ar(100 + (env * 300) + (LocalIn.ar * 500) + WhiteNoise.ar(2000), 0, \mul.kr(1));
				sig = sig;
				sig = Clip.ar(sig.softclip, env.neg * 0.6, env * 0.7) * env;
				sig = Pan2.ar(sig, \pan.kr(0));
				sig = sig * 0.5;
				sig = RLPF.ar(sig, 300 + (env * 900), 0.735) * 0.9;
				sig = HPF.ar(sig, 300);
				LocalOut.ar(sig.sum);
				sig = Clip.ar(sig, -0.5, 0.5);
				SendReply.ar(send, '/snareEnv', env);
				SendReply.ar(send, '/snareAmp', amp);
				SendReply.ar(send, '/snareSig', sig.abs);
				Out.ar(\out.kr(0), sig);
			}).add;
			);

			(Ndef(\snareFX, {
				var in, del;
				in = In.ar(~snareBus, 2);
				in = FreeVerb.ar(in, 0.025, SinOsc.ar(0.03, 0, 0.4).abs, 0.8);
				del = FreeVerb.ar(in, 1, SinOsc.ar(0.03, 0, 0.4).abs, 0.8);
				del = DelayN.ar(del, 0.15 * ~tr, 0.15 * ~tr);
				in = in.blend(del, 0.35);
				del = DelayN.ar(in, 0.5 * ~tr, 0.5 * ~tr);
				in = in.blend(del, 0.1);

			}));

			(Ndef(\kickFX, {
				var in;
				in = In.ar(~kickBus, 2);
				in = in.blend(in.softclip, 0.1);
				in = FreeVerb.ar(in, 0.157, SinOsc.ar(0.75, 0, 0.18).abs, 0.9);
				in = in.blend(in.softclip, 0.3) * 0.875;
				in = LPF.ar(in, 585).softclip;

			}));

			(Ndef(\bassFX, {
				var in;
				in = In.ar(~bassBus, 2);
				in = in.blend(Splay.ar(FreeVerb.ar(in), 15), 0.7);
			}));

			(Ndef(\synthFX, {
				var in, del;
				in = In.ar(~synthBus, 2);
				in = FreeVerb.ar(in, 0.3, 0.3, 0.3);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.125);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.075) * 1.1;
				in = RLPF.ar(in, 9555, 0.8);

			}));



			(Pdef(\bass, Pbind(
				\instrument, \bass,
				\dur, Pseq([0.5, 0.5, 0.25, 0.25, 0.125, 0.125, 0.125, 0.125, 0.125, 0.125, 0.125, 0.125, 0.5, 1, 1], inf) * ~tr,
				\freq, Pseq(~key, inf) * Prand([0.25, 0.25, 0.5, 0.25, 0.5, 1], inf) * ~fr,
				\dec, Pwhite(0.05, [0.1, 0.25, 0.35].choose, inf) * 2.4 * ~tr,
				\amp, 1,
				\mul, 0.68,
				\lp, Pwhite(200, 3000, inf),
				\lq, Pwhite(0.4888, 0.9, inf),
				\mmul, Pwhite(10.0, 40.0, inf),
				\pan, Pwhite(-0.2375, 0.1, inf),
				\r, Pwhite(0.05, 1.0, inf) * Pwhite(0.3, 9.5, inf),
				\out, ~bassBus
			)));

			(SynthDef.new(\kick, {
				var env, sig, amp, send;
				send = Impulse.ar(5);
				env = EnvGen.kr(Env([0, \amp.kr(1), 0.45, 0], [\atk.kr, \dec.kr(0.1), 0.02], [4, -1, -4]), doneAction: 2);
				amp = \amp.kr;
				sig = SinOsc.ar([10, 5] + (env * [70, 80]) + (LocalIn.ar * 550), 0, \mul.kr(1)).sum * 0.625;
				sig = sig.blend(SinOsc.ar(20 + (env * 100), 0, \mul.kr), 0.2) * env;
				sig = Clip.ar(sig, env.neg * 1.95, env * 1.95) * env;

				sig = Pan2.ar(sig, \pan.kr(0));
				sig = sig * 0.36;
				sig = RLPF.ar(sig, 30 + (env * 370), 0.235) * 0.9;
				LocalOut.ar(sig.sum);
				sig = Clip.ar(sig, -0.5, 0.5);
				SendReply.ar(send, '/kickAmp', amp);
				SendReply.ar(send, '/kickSig', sig.abs);
				SendReply.ar(send, '/kickEnv', env);
				Out.ar(\out.kr(0), sig);
			}).add;
			);

			(Pdef(\synths, Pbind(
				\instrument, \synth,
				\dur, Pseq([0.1, 0.1, 0.1, 0.1, 0.1, 4], inf) * ~tr,
				\atk, Pdef([0.5, 0.2, 0.15, 0.05, 0.01, 0.0001], inf),
				\amp, 1,
				\mul, 0.7,
				\dec, 5.2,
				\r, Prand([0.5, 0.25, 1.5, 2.5, 3.5, 4.5], inf),
				\freq, Pseq([~key[0], ~key[2], ~key[4], ~key[2], Prand(~key, 3)], inf) * Prand([2, 4, 4, 8, 8], inf) * ~fr,
				\mmul, Pwhite(0.5, 5.5, inf),
				\pan, Pwhite(-1.0, 1.0, inf),
				\out, ~synthBus

			)));

			(Pdef(\snare, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([2, 0.25, 0.25, 0.5, 0.125, 0.125, 0.125, 0.125, 0.25, 0.25, 1], inf) * ~tr,
				\amp, 2.75,
				\atk, 0.00001,
				\dec, 0.2,
				\pan, Pwhite(-0.2, 0.45, inf),
				\mul, 0.325,
				\out, ~snareBus
			)));

			(Pdef(\snare2, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([5, 2.5/2, 2.5/2, 2.5, 2.5, 2.5, 5, 2.5/2, 2.5/2, 2.5], inf) * ~tr,
				\amp, 5.75,
				\atk, 0.00001,
				\dec, 0.39,
				\pan, 0.15,
				\mul, 0.16,
				\out, ~snareBus
			)));

			(Pdef(\kick, Pbind(
				\instrument, \kick,
				\dur, Pseq([1, 0.5, 0.5, 1, 0.33, 0.33, 0.34, 0.25, 0.25, 0.25, 0.125, 0.125, 0.2, 0.2, 0.2, 0.2, 0.2, 1, 1, 0.33, 0.33, 0.34, 0.25, 0.25, 0.25, 0.125, 0.125, 1, 0.5, 0.5, 1, 0.33, 0.33, 0.34, 0.25, 0.25, 0.25, 0.125, 0.125, 0.2, 0.2, 0.2, 0.2, 0.2, 1, 1, 0.33, 0.33, 0.34, 0.25, 0.25, 0.25, 0.125, 0.125, 1, 0.5, 0.5, 1, 0.33, 0.33, 0.34, 0.25, 0.25, 0.25, 0.125, 0.125], inf) * ~tr,
				\amp, 1.215,
				\dec, 0.225,
				\atk, 0.0000001,
				\mul, 0.6,
				\pan, Pwhite(-0.05, 0.125, inf),
				\out, ~kickBus
			)));

			(Pdef(\hats, Pbind(
				\instrument, Curt.hat2,
				\amp, 1.5,
				\in, Pseq([3500, 3000, 2700], inf),
				\dec, [0.08, 0.1, 0.2, 0.2, 0.25].choose,
				\dur, Pseq([0.25, 0.25, 0.25, 0.25, Pseq([0.4], 5), 0.5, 0.5, 0.25, 0.25, 0.25, 0.25, 0.5, 0.25, 0.25], inf) * ~tr,
				\mul, Pseq([1.8, 1.7, 1.6, 1.5, 1.6, 1.7], inf) * [0.7, 0.8].choose,
				\pan, 0.25
			)));


			Ndef(\kickFX).play;
			Ndef(\snareFX).play;
			Ndef(\bassFX).play;
			Ndef(\synthFX).play;


			Pdef(\bass).play;
			Pdef(\kick).play;
			Pdef(\snare).play;
			Pdef(\snare2).play;
			Pdef(\hats).play;
			Pdef(\synths).play;

		});

		(~sec2 = {

			(Ndef(\snareFX, {
				var in, del;
				in = In.ar(~snareBus, 2);
				in = FreeVerb.ar(in, 0.025, SinOsc.ar(0.03, 0, 0.4).abs, 0.8);
				del = FreeVerb.ar(in, 1, SinOsc.ar(0.03, 0, 0.4).abs, 0.8);
				del = DelayN.ar(del, 0.15 * ~tr, 0.15 * ~tr);
				in = in.blend(del, 0.35);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.07);
			}));

			(Ndef(\kickFX, {
				var in;
				in = In.ar(~kickBus, 2);
				in = in.blend(in.softclip, 0.1);
				in = FreeVerb.ar(in, 0.1, SinOsc.ar(0.75, 0, 0.18).abs, 0.9);
				in = in.blend(in.softclip, 0.3) * 0.875;
				in = LPF.ar(in, 785).softclip;

			}));

			(Ndef(\bassFX, {
				var in;
				in = In.ar(~bassBus, 2);
				in = in.blend(Splay.ar(FreeVerb.ar(in), 15), 0.7);
			}));


			(Pdef(\bass, Pbind(
				\instrument, \bass,
				\dur, Pseq([0.5, 0.5, 0.25, 0.25, 0.125, 0.125, 0.125, 0.125, 0.125, 0.125, 0.125, 0.125, 0.5, 1, 1], inf) * ~tr,
				\freq, Pseq(~key, inf) * Prand([0.25, 0.25, 0.5, 0.25, 0.5, 1], inf) * ~fr,
				\dec, Pwhite(0.05, [0.1, 0.25

				].choose, inf) * 2.4 * ~tr,
				\amp, 1,
				\mul, 0.68,
				\lp, Pwhite(200, 3000, inf),
				\lq, Pwhite(0.4888, 0.9, inf),
				\mmul, Pwhite(10.0, 35.0, inf),
				\pan, Pwhite(-0.2375, 0.1, inf),
				\r, Pwhite(0.025, 1.25, inf) * Pwhite(0.3, 9.5, inf),
				\out, ~bassBus
			)));

			(Pdef(\synths, Pbind(
				\instrument, \synth,
				\dur, Pseq([1, 0.25, 0.125, 0.125, 0.125, 0.125, 0.25, 3], inf) * ~tr,
				\atk, Pdef([0.5, 0.2, 0.15, 0.05, 0.01, 0.0001], inf),
				\amp, 1,
				\mul, 0.7,
				\dec, 5.2,
				\r, Prand([0.5, 0.25, 1.5, 2.5, 3.5, 4.5], inf),
				\pan, Pwhite(-1.0, 1.0, inf),
				\freq, Pseq([~key[0], ~key[2], ~key[4], ~key[2], Prand(~key, 3)], inf) * Prand([2, 4, 8, 8, 8], inf) * ~fr,
				\mmul, Pwhite(0.5, 5.5, inf),
				\out, ~synthBus

			)));

			(Pdef(\kick, Pbind(
				\instrument, \kick,
				\dur, Pseq([1, 0.5, 0.5, 1, 0.33, 0.33, 0.34, 0.25, 0.25, 0.25, 0.125, 0.125, 0.2, 0.2, 0.2, 0.2, 0.2, 1, 1, 0.33, 0.33, 0.34, 0.25, 0.25, 0.25, 0.125, 0.125, 1, 0.5, 0.5, 1, 0.33, 0.33, 0.34, 0.25, 0.25, 0.25, 0.125, 0.125, 0.2, 0.2, 0.2, 0.2, 0.2, 1, 1, 0.33, 0.33, 0.34, 0.25, 0.25, 0.25, 0.125, 0.125, 1, 0.5, 0.5, 1, 0.33, 0.33, 0.34, 0.25, 0.25, 0.25, 0.125, 0.125], inf) * ~tr,
				\amp, 1.215,
				\dec, 0.225,
				\atk, 0.0000001,
				\mul, 0.6,
				\pan, Pwhite(-0.05, 0.125, inf),
				\out, ~kickBus
			)));

			(Pdef(\snare, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([0.5, 0.25, 0.25], inf) * ~tr,
				\amp, 2.95,
				\atk, 0.00001,
				\dec, 0.2,
				\pan, Pwhite(-0.2, 0.45, inf),
				\mul, 0.4,
				\out, ~snareBus
			)));

			(Pdef(\snare2, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([5, 2.5/2, 2.5/2, 2.5, 2.5, 2.5, 5, 2.5/2, 2.5/2, 2.5], inf) * ~tr,
				\amp, 5.75,
				\atk, 0.00001,
				\dec, 0.39,
				\pan, 0.15,
				\mul, 0.16,
				\out, ~snareBus
			)));

			(Pdef(\hats, Pbind(
				\instrument, Curt.hat2,
				\amp, 1.5,
				\in, Pseq([3500, 3000, 2700], inf),
				\dec, [0.08, 0.1, 0.2, 0.2, 0.25].choose,
				\dur, Pseq([0.25, 0.25, 0.25, 0.25, Pseq([0.4], 5), 0.5, 0.5, 0.25, 0.25, 0.25, 0.25, 0.5, 0.25, 0.25], inf) * ~tr,
				\mul, Pseq([1.8, 1.7, 1.6, 1.5, 1.6, 1.7], inf) * [0.7, 0.8].choose,
				\pan, 0.25
			)));


			Pdef(\bass).play;
			Pdef(\kick).play;
			Pdef(\snare).play;
			Pdef(\snare2).play;
			Pdef(\hats).play;

		});


		(~sec3 = {

			(Ndef(\synthFX, {
				var in, del;
				in = In.ar(~synthBus, 2);
				in = FreeVerb.ar(in, 0.3, 0.3, 0.3);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.125);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.075) * 1.1;
				in = RLPF.ar(in, 9555, 0.8);
				in = FreeVerb.ar(in, 0.3, 0.4, 0.8);

			}));

			(Ndef(\snareFX, {
				var in, del;
				in = In.ar(~snareBus, 2);
				in = FreeVerb.ar(in, 0.025, SinOsc.ar(0.03, 0, 0.4).abs, 0.8);
				del = FreeVerb.ar(in, 1, SinOsc.ar(0.03, 0, 0.4).abs, 0.8);
				del = DelayN.ar(del, 0.15 * ~tr, 0.15 * ~tr);
				in = in.blend(del, 0.35);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.07);
			}));

			(Ndef(\kickFX, {
				var in;
				in = In.ar(~kickBus, 2);
				in = in.blend(in.softclip, 0.1);
				in = FreeVerb.ar(in, 0.1, SinOsc.ar(0.75, 0, 0.18).abs, 0.9);
				in = in.blend(in.softclip, 0.3) * 0.875;
				in = LPF.ar(in, 785).softclip;

			}));

			(Ndef(\bassFX, {
				var in;
				in = In.ar(~bassBus, 2);
				in = in.blend(Splay.ar(FreeVerb.ar(in), 15), 0.7);
			}));


			(Pdef(\bass, Pbind(
				\instrument, \bass,
				\dur, Pseq([1, 0.25, 0.25, 0.25, 0.125, 0.125, 0.125, 0.125, 0.125, 0.125, 0.5, 1, 1], inf) * ~tr,
				\freq, Pseq(~key, inf) * Prand([0.25, 0.25, 0.5, 0.25, 0.5, 1], inf) * ~fr,
				\dec, Pwhite(0.05, [0.1, 0.25, 0.35].choose, inf) * 2.4 * ~tr,
				\amp, 1,
				\mul, 0.68,
				\lp, Pwhite(200, 3000, inf),
				\lq, Pwhite(0.4888, 0.9, inf),
				\mmul, Pwhite(10.0, 35.0, inf),
				\pan, Pwhite(-0.2375, 0.1, inf),
				\r, Pwhite(0.05, 2.5, inf) * Pwhite(0.3, 9.5, inf),
				\out, ~bassBus
			)));

			(Pdef(\kick, Pbind(
				\instrument, \kick,
				\dur, Pseq([0.2, 0.2, 0.2, 0.2, 0.2, 0.5, 0.5, 1, 0.33, 0.33, 0.34, 0.25, 0.25, 0.25, 0.125, 0.125], inf) * ~tr,
				\amp, 1.215,
				\dec, 0.225,
				\atk, 0.0000001,
				\mul, 0.6,
				\pan, Pwhite(-0.05, 0.125, inf),
				\out, ~kickBus
			)));

			(Pdef(\snare, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([0.5, 0.25, 0.25], inf) * ~tr,
				\amp, 2.95,
				\atk, 0.00001,
				\dec, 0.2,
				\pan, Pwhite(-0.2, 0.45, inf),
				\mul, 0.4,
				\out, ~snareBus
			)));

			(Pdef(\snare2, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([5, 2.5/2, 2.5/2, 2.5, 2.5, 2.5, 5, 2.5/2, 2.5/2, 2.5], inf) * ~tr,
				\amp, 5.75,
				\atk, 0.00001,
				\dec, 0.39,
				\pan, 0.15,
				\mul, 0.16,
				\out, ~snareBus
			)));

			(Pdef(\hats, Pbind(
				\instrument, Curt.hat2,
				\amp, 1.5,
				\in, Pseq([3500, 3000, 2700], inf),
				\dec, [0.08, 0.1, 0.2, 0.2, 0.25].choose,
				\dur, Pseq([0.5, 0.25, 0.25, 0.5, 0.25, 0.125, 0.125, 1, 1, 0.5, 0.5], inf) * ~tr * 2,
				\mul, Pseq([1.8, 1.7, 1.6, 1.5, 1.6, 1.7], inf) * [0.7, 0.8].choose,
				\pan, 0.25
			)));


			Pdef(\bass).play;
			Pdef(\kick).play;
			Pdef(\snare).play;
			Pdef(\snare2).play;
			Pdef(\hats).play;

		});


		(~sec4 = {

			(Ndef(\snareFX, {
				var in, del;
				in = In.ar(~snareBus, 2);
				in = FreeVerb.ar(in, 0.025, SinOsc.ar(0.03, 0, 0.4).abs, 0.8);
				del = FreeVerb.ar(in, 1, SinOsc.ar(0.03, 0, 0.4).abs, 0.8);
				del = DelayN.ar(del, 0.15 * ~tr, 0.15 * ~tr);
				in = in.blend(del, 0.35);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.07);
			}));

			(Ndef(\kickFX, {
				var in;
				in = In.ar(~kickBus, 2);
				in = in.blend(in.softclip, 0.1);
				in = FreeVerb.ar(in, 0.1, SinOsc.ar(0.75, 0, 0.18).abs, 0.9);
				in = in.blend(in.softclip, 0.3) * 0.875;
				in = LPF.ar(in, 785).softclip;

			}));

			(Ndef(\bassFX, {
				var in;
				in = In.ar(~bassBus, 2);
				in = in.blend(Splay.ar(FreeVerb.ar(in), 11), 0.7);
			}));


			(Pdef(\bass, Pbind(
				\instrument, \bass,
				\dur, Pseq([1, 1, 1, 0.5, 0.5, 1], inf) * ~tr,
				\freq, Prand(~tuning, inf) * Prand([0.25, 0.25, 0.5, 0.25, 0.5, 1], inf) * ~fr,
				\dec, Pseq([0.5, 0.5, 0.8, 1, 0.3, 0.3, 1], inf) * 2.4 * ~tr,
				\amp, 1,
				\mul, 0.68,
				\lp, Pwhite(200, 3000, inf),
				\lq, Pwhite(0.4888, 0.9, inf),
				\mmul, Pwhite(1.0, 15.0, inf),
				\pan, Pwhite(-0.2375, 0.1, inf),
				\r, Pwhite(0.125, 0.2, inf) * Pwhite(0.3, 9.5, inf),
				\out, ~bassBus
			)));

			(Pdef(\synths, Pbind(
				\instrument, \synth,
				\dur, Pseq([0.1, 0.1, 0.1, 0.1, 0.1, 4], inf) * ~tr,
				\atk, Pdef([0.5, 0.2, 0.15, 0.05, 0.01, 0.0001], inf),
				\amp, 1,
				\mul, 0.7,
				\dec, 5.2,
				\r, Prand([0.5, 0.25, 1.5, 2.5, 3.5, 4.5], inf),
				\freq, Pseq([~key[0], ~key[2], ~key[4], ~key[2], Prand(~key, 3)], inf) * Prand([2, 4, 4, 8, 8], inf) * ~fr,
				\mmul, Pwhite(0.5, 5.5, inf),
				\pan, Pwhite(-1.0, 1.0, inf),
				\out, ~synthBus

			)));

			(Pdef(\kick, Pbind(
				\instrument, \kick,
				\dur, Pseq([1, 1, 1, 0.33, 0.33, 0.34, 0.25, 0.25, 0.25, 0.125, 0.125], inf) * ~tr,
				\amp, 1.215,
				\dec, 0.225,
				\atk, 0.0000001,
				\mul, 0.6,
				\pan, Pwhite(-0.05, 0.125, inf),
				\out, ~kickBus
			)));

			(Pdef(\snare, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([0.5, 0.25, 0.25], inf) * ~tr,
				\amp, 2.95,
				\atk, 0.00001,
				\dec, 0.2,
				\pan, Pwhite(-0.2, 0.45, inf),
				\mul, 0.4,
				\out, ~snareBus
			)));

			(Pdef(\snare2, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([5, 2.5/2, 2.5/2, 2.5, 2.5, 2.5], inf) * ~tr,
				\amp, 5.75,
				\atk, 0.00001,
				\dec, 0.39,
				\pan, 0.15,
				\mul, 0.16,
				\out, ~snareBus
			)));

			(Pdef(\hats, Pbind(
				\instrument, Curt.hat2,
				\amp, 1.5,
				\in, Pseq([3500, 3000, 2700], inf),
				\dec, [0.08, 0.1, 0.2, 0.2, 0.25].choose,
				\dur, Pseq([0.5, 0.25, 0.25, 0.5, 0.25, 0.125, 0.125, 1, 1, 0.5, 0.5], inf) * ~tr,
				\mul, Pseq([1.8, 1.7, 1.6, 1.5, 1.6, 1.7], inf) * [0.7, 0.8].choose,
				\pan, 0.25
			)));


			Pdef(\bass).play;
			Pdef(\kick).play;
			Pdef(\snare).play;
			Pdef(\snare2).play;
			Pdef(\hats).stop;

		});

		(~sec5 = {

			(Ndef(\snareFX, {
				var in, del;
				in = In.ar(~snareBus, 2);
				in = FreeVerb.ar(in, 0.025, SinOsc.ar(0.03, 0, 0.4).abs, 0.8);
				del = FreeVerb.ar(in, 1, SinOsc.ar(0.03, 0, 0.4).abs, 0.8);
				del = DelayN.ar(del, 0.15 * ~tr, 0.15 * ~tr);
				in = in.blend(del, 0.35);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.07);
			}));

			(Ndef(\kickFX, {
				var in;
				in = In.ar(~kickBus, 2);
				in = in.blend(in.softclip, 0.1);
				in = FreeVerb.ar(in, 0.3, SinOsc.ar(0.75, 0, 0.28).abs, 0.9);
				in = in.blend(in.softclip, 0.3) * 0.875;
				in = LPF.ar(in, 785).softclip;

			}));

			(Ndef(\bassFX, {
				var in;
				in = In.ar(~bassBus, 2);
				in = in.blend(Splay.ar(FreeVerb.ar(in), 11), 0.7);
			}));


			(Pdef(\bass, Pbind(
				\instrument, \bass,
				\dur, Pseq([1, 1, 1, 0.5, 0.5, 1], inf) * ~tr,
				\freq, Prand(~tuning, inf) * Prand([0.25, 0.25, 0.5, 0.25, 0.5, 1], inf) * ~fr,
				\dec, Pseq([0.5, 0.5, 0.8, 1, 0.3, 0.3, 1], inf) * 2.4 * ~tr,
				\amp, 1,
				\mul, 0.68,
				\lp, Pwhite(200, 3000, inf),
				\lq, Pwhite(0.4888, 0.9, inf),
				\mmul, Pwhite(1.0, 15.0, inf),
				\pan, Pwhite(-0.2375, 0.1, inf),
				\r, Pwhite(0.125, 0.2, inf) * Pwhite(0.3, 9.5, inf),
				\out, ~bassBus
			)));

			(Pdef(\kick, Pbind(
				\instrument, \kick,
				\dur, Pseq([1, 1, 1, 0.33, 0.33, 0.34, 0.5, 0.5], inf) * ~tr,
				\amp, 1.215,
				\dec, 0.225,
				\atk, 0.0000001,
				\mul, 0.6,
				\pan, Pwhite(-0.05, 0.125, inf),
				\out, ~kickBus
			)));

			(Pdef(\snare, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([0.5, 0.25, 0.25], inf) * ~tr,
				\amp, 2.95,
				\atk, 0.00001,
				\dec, 0.2,
				\pan, Pwhite(-0.2, 0.45, inf),
				\mul, 0.4,
				\out, ~snareBus
			)));

			(Pdef(\snare2, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([5, 2.5/2, 2.5/2, 2.5, 2.5, 2.5], inf) * ~tr,
				\amp, 5.75,
				\atk, 0.00001,
				\dec, 0.39,
				\pan, 0.15,
				\mul, 0.16,
				\out, ~snareBus
			)));

			(Pdef(\hats, Pbind(
				\instrument, Curt.hat2,
				\amp, 1.5,
				\in, Pseq([3500, 3000, 2700], inf),
				\dec, [0.08, 0.1, 0.2, 0.2, 0.25].choose,
				\dur, Pseq([0.5, 0.25, 0.25, 0.5, 0.25, 0.125, 0.125, 1, 1, 0.5, 0.5], inf) * ~tr,
				\mul, Pseq([1.8, 1.7, 1.6, 1.5, 1.6, 1.7], inf) * [0.7, 0.8].choose,
				\pan, 0.25
			)));




			Pdef(\bass).play;
			Pdef(\kick).play;
			Pdef(\snare).play;
			Pdef(\snare2).play;
			Pdef(\hats).stop;

		});

		(~sec6 = {

			(Ndef(\snareFX, {
				var in, del;
				in = In.ar(~snareBus, 2);
				in = FreeVerb.ar(in, 0.025, SinOsc.ar(0.03, 0, 0.4).abs, 0.8);
				del = FreeVerb.ar(in, 1, SinOsc.ar(0.03, 0, 0.4).abs, 0.8);
				del = DelayN.ar(del, 0.15 * ~tr, 0.15 * ~tr);
				in = in.blend(del, 0.35);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.07);
			}));

			(Ndef(\kickFX, {
				var in;
				in = In.ar(~kickBus, 2);
				in = in.blend(in.softclip, 0.1);
				in = FreeVerb.ar(in, 0.6, 0.9, 0.9);
				in = in.blend(in.softclip, 0.3) * 0.875;
				in = LPF.ar(in, 1785).softclip;

			}));

			(Ndef(\bassFX, {
				var in;
				in = In.ar(~bassBus, 2);
				in = in.blend(Splay.ar(FreeVerb.ar(in), 11), 0.7);
			}));


			(Pdef(\bass, Pbind(
				\instrument, \bass,
				\dur, Pseq([1, 1, 1, 0.5, 0.5, 1], inf) * ~tr,
				\freq, Pseq([~tuning[0], ~tuning[0], ~tuning[2], ~tuning[1], ~tuning[4], ~tuning[0], ~tuning[3], ~tuning[2]], inf) * Prand([0.25, 0.25, 0.5, 0.25, 0.5, 1], inf) * ~fr,
				\dec, Pseq([0.5, 0.5, 0.8, 1, 0.3, 0.3, 1], inf) * 2.4 * ~tr,
				\amp, 1,
				\mul, 0.68,
				\lp, Pwhite(200, 3000, inf),
				\lq, Pwhite(0.4888, 0.9, inf),
				\mmul, Pwhite(1.0, 15.0, inf),
				\pan, Pwhite(-0.2375, 0.1, inf),
				\r, Pwhite(0.125, 0.2, inf) * Pwhite(0.3, 9.5, inf),
				\out, ~bassBus
			)));

			(Pdef(\kick, Pbind(
				\instrument, \kick,
				\dur, Pseq([1, 0.5, 0.5, 1, 1, 1, 2, 2, 1, 2, 3, 3, 2, 5], inf) * ~tr,
				\amp, 1.215,
				\dec, 0.425,
				\atk, 0.0000001,
				\mul, 0.6,
				\pan, Pwhite(-0.05, 0.125, inf),
				\out, ~kickBus
			)));

			(Pdef(\snare, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([0.5, 0.25, 0.25], inf) * ~tr,
				\amp, 2.95,
				\atk, 0.00001,
				\dec, 0.2,
				\pan, Pwhite(-0.2, 0.45, inf),
				\mul, 0.4,
				\out, ~snareBus
			)));

			(Pdef(\snare2, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([5, 2.5/2, 2.5/2, 2.5, 2.5, 2.5], inf) * ~tr * 0.5,
				\amp, 5.75,
				\atk, 0.00001,
				\dec, 0.39,
				\pan, 0.15,
				\mul, 0.16,
				\out, ~snareBus
			)));

			(Pdef(\hats, Pbind(
				\instrument, Curt.hat2,
				\amp, 1.5,
				\in, Pseq([3500, 3000, 2700], inf),
				\dec, [0.08, 0.1, 0.2, 0.2, 0.25].choose,
				\dur, Pseq([0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.25, 0.25, 0.125, 0.125], inf) * ~tr,
				\mul, Pseq([1.8, 1.7, 1.6, 1.5, 1.6, 1.7], inf) * [0.7, 0.8].choose,
				\pan, 0.25
			)));




			Pdef(\bass).play;
			Pdef(\kick).play;
			Pdef(\snare).play;
			Pdef(\snare2).play;
			Pdef(\hats).play;

		});

		(~sec7 = {

			(Ndef(\synthFX, {
				var in, del;
				in = In.ar(~synthBus, 2);
				in = FreeVerb.ar(in, 0.3, 0.3, 0.3);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.125);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.075) * 1.1;
				in = RLPF.ar(in, 9555, 0.8);
				in = FreeVerb.ar(in, 0.6, 0.7, 0.7) * 1.2;

			}));


			(Ndef(\snareFX, {
				var in, del;
				in = In.ar(~snareBus, 2);
				in = FreeVerb.ar(in, 0.5, 1, 0.8);
				del = FreeVerb.ar(in, 1, 1, 0.9);
				del = DelayN.ar(del, 0.15 * ~tr, 0.15 * ~tr);
				in = in.blend(del, 0.35);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.07);
			}));

			(Ndef(\kickFX, {
				var in;
				in = In.ar(~kickBus, 2);
				in = in.blend(in.softclip, 0.1);
				in = FreeVerb.ar(in, 0.6, 0.9, 0.9);
				in = in.blend(in.softclip, 0.3) * 0.875;
				in = LPF.ar(in, 1785).softclip;

			}));

			(Ndef(\bassFX, {
				var in;
				in = In.ar(~bassBus, 2);
				in = in.blend(Splay.ar(FreeVerb.ar(in), 11), 0.7);
			}));


			(Pdef(\bass, Pbind(
				\instrument, \bass,
				\dur, Pseq([1, 1, 1, 0.5, 0.5, 1], inf) * ~tr,
				\freq, Pseq([~tuning[0], ~tuning[0], ~tuning[2], ~tuning[1], ~tuning[4], ~tuning[0], ~tuning[3], ~tuning[2]], inf) * Prand([0.25, 0.25, 0.5, 0.25, 0.5, 1], inf) * ~fr,
				\dec, Pseq([0.5, 0.5, 0.8, 1, 0.3, 0.3, 1], inf) * 2.4 * ~tr,
				\amp, 1,
				\mul, 0.68,
				\lp, Pwhite(200, 3000, inf),
				\lq, Pwhite(0.4888, 0.9, inf),
				\mmul, Pwhite(1.0, 15.0, inf),
				\pan, Pwhite(-0.2375, 0.1, inf),
				\r, Pwhite(0.125, 0.2, inf) * Pwhite(0.3, 9.5, inf),
				\out, ~bassBus
			)));

			(Pdef(\kick, Pbind(
				\instrument, \kick,
				\dur, Pseq([1, 0.5, 0.5, 1, 1, 1, 2, 2, 1, 2, 3, 3, 2, 5], inf) * ~tr,
				\amp, 1.215,
				\dec, 0.425,
				\atk, 0.0000001,
				\mul, 0.6,
				\pan, Pwhite(-0.05, 0.125, inf),
				\out, ~kickBus
			)));

			(Pdef(\snare, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare], inf),
				\dur, 1 * ~tr,
				\amp, 2.95,
				\atk, 0.00001,
				\dec, 0.2,
				\pan, Pwhite(-0.2, 0.45, inf),
				\mul, 0.4,
				\out, ~snareBus
			)));

			(Pdef(\snare2, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([5, 2.5/2, 2.5/2, 2.5, 2.5, 2.5], inf) * ~tr * 0.5,
				\amp, 5.75,
				\atk, 0.00001,
				\dec, 0.39,
				\pan, 0.15,
				\mul, 0.16,
				\out, ~snareBus
			)));

			(Pdef(\hats, Pbind(
				\instrument, Curt.hat2,
				\amp, 1.5,
				\in, Pseq([3500, 3000, 2700], inf),
				\dec, [0.08, 0.1, 0.2, 0.2, 0.25].choose,
				\dur, Pseq([0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.25, 0.25, 0.125, 0.125], inf) * ~tr,
				\mul, Pseq([1.8, 1.7, 1.6, 1.5, 1.6, 1.7], inf) * [0.7, 0.8].choose,
				\pan, 0.25,
				\out, ~snareBus
			)));


			Pdef(\bass).play;
			Pdef(\kick).play;
			Pdef(\snare).play;
			Pdef(\snare2).stop;
			Pdef(\hats).play;

		});

		(~sec8 = {

			(Ndef(\synthFX, {
				var in, del;
				in = In.ar(~synthBus, 2);
				in = FreeVerb.ar(in, 0.3, 0.3, 0.3);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.125);
				in = RLPF.ar(in, 9555, 0.8);
				in = FreeVerb.ar(in, 0.8, 0.9, 0.5) * 1.2;

			}));


			(Ndef(\snareFX, {
				var in, del;
				in = In.ar(~snareBus, 2);
				in = FreeVerb.ar(in, 0.5, 1, 0.8);
				del = FreeVerb.ar(in, 1, 1, 0.9);
				del = DelayN.ar(del, 0.15 * ~tr, 0.15 * ~tr);
				in = in.blend(del, 0.35);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.1);
				del = DelayN.ar(in, 0.25 * ~tr, 0.25 * ~tr);
				in = in.blend(del, 0.07);
			}));

			(Ndef(\kickFX, {
				var in;
				in = In.ar(~kickBus, 2);
				in = in.blend(in.softclip, 0.1);
				in = FreeVerb.ar(in, 0.6, 0.9, 0.9);
				in = in.blend(in.softclip, 0.3) * 0.875;
				in = LPF.ar(in, 1785).softclip;

			}));

			(Ndef(\bassFX, {
				var in;
				in = In.ar(~bassBus, 2);
				in = in.blend(Splay.ar(FreeVerb.ar(in), 11), 0.7);
			}));


			(Pdef(\bass, Pbind(
				\instrument, \bass,
				\dur, Pseq([1, 1, 1, 0.5, 0.5, 1], inf) * ~tr,
				\freq, Pseq([~tuning[0], ~tuning[0], ~tuning[2], ~tuning[1], ~tuning[4], ~tuning[0], ~tuning[3], ~tuning[2]], inf) * Prand([0.25, 0.25, 0.5, 0.25, 0.5, 1], inf) * ~fr,
				\dec, Pseq([0.5, 0.5, 0.8, 1, 0.3, 0.3, 1], inf) * 4.4 * ~tr,
				\amp, 1,
				\mul, 0.68,
				\lp, Pwhite(200, 3000, inf),
				\lq, Pwhite(0.4888, 0.9, inf),
				\mmul, Pwhite(1.0, 45.0, inf),
				\pan, Pwhite(-0.2375, 0.1, inf),
				\r, Pwhite(0.025, 0.2, inf) * Pwhite(0.3, 9.5, inf),
				\out, ~bassBus
			)));

			(Pdef(\kick, Pbind(
				\instrument, \kick,
				\dur, Pseq([1, 0.5, 0.5, 1, 1, 1, 2, 2, 1, 2, 3, 3, 2, 5], inf) * ~tr,
				\amp, 1.215,
				\dec, 0.425,
				\atk, 0.0000001,
				\mul, 0.6,
				\pan, Pwhite(-0.05, 0.125, inf),
				\out, ~kickBus
			)));

			(Pdef(\snare, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare], inf),
				\dur, 1 * ~tr,
				\amp, 2.95,
				\atk, 0.00001,
				\dec, 0.2,
				\pan, Pwhite(-0.2, 0.45, inf),
				\mul, 0.4,
				\out, ~snareBus
			)));

			(Pdef(\snare2, Pbind(
				\instrument, Pseq([\rest, \snare, \snare, \snare, \snare, \snare, \snare], inf),
				\dur, Pseq([5, 2.5/2, 2.5/2, 2.5, 2.5, 2.5], inf) * ~tr * 0.5,
				\amp, 5.75,
				\atk, 0.00001,
				\dec, 0.39,
				\pan, 0.15,
				\mul, 0.16,
				\out, ~snareBus
			)));

			(Pdef(\synths, Pbind(
				\instrument, \synth,
				\dur, Pseq([1, 0.25, 0.125, 0.125, 0.125, 0.125, 0.25, 3], inf) * ~tr,
				\atk, Pdef([0.5, 0.2, 0.15, 0.05, 0.01, 0.0001], inf),
				\amp, 1,
				\mul, 0.7,
				\dec, 3,
				\r, Prand([0.5, 0.25, 1.5, 2.5, 3.5, 4.5], inf),
				\pan, Pwhite(-1.0, 1.0, inf),
				\freq, Pseq([~key[0], ~key[2], ~key[4], ~key[2], Prand(~key, 3)], inf) * Prand([2, 4, 8, 8, 8], inf) * ~fr,
				\mmul, Pwhite(0.5, 5.5, inf),
				\out, ~synthBus

			)));

			(Pdef(\hats, Pbind(
				\instrument, Curt.hat2,
				\amp, 1.5,
				\in, Pseq([3500, 3000, 2700], inf),
				\dec, [0.08, 0.1, 0.2, 0.2, 0.25].choose,
				\dur, Pseq([0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.25, 0.25, 0.125, 0.125], inf) * ~tr,
				\mul, Pseq([1.8, 1.7, 1.6, 1.5, 1.6, 1.7], inf) * [0.7, 0.8].choose,
				\pan, 0.25
			)));




			Pdef(\bass).play;
			Pdef(\kick).play;
			Pdef(\snare).stop;
			Pdef(\snare2).stop;
			Pdef(\hats).stop;

		});
	}

	*defTrack {
		(Tdef(\track, {
			~osc.();
			loop{

				~tr = rrand(0.9, 1.2);
				~fr = rrand(0.9, 1.2);

				~tonic = [56, 58, 59, 57].choose;
				~di = [12/22, 12/21, 12/20].choose;
				(
					~tuning = [~tonic, ~tonic + ~di, ~tonic + (~di * 2), ~tonic + (~di * 3),
						~tonic + (~di * 4), ~tonic + (~di * 5), ~tonic + (~di * 6), ~tonic + (~di * 7),
						~tonic + (~di * 8), ~tonic + (~di * 9), ~tonic + (~di * 10),
						~tonic + (~di * 11),
						~tonic + (~di * 12), ~tonic + (~di * 13), ~tonic + (~di * 14),
						~tonic + (~di * 15),
						~tonic + (~di * 16), ~tonic + (~di * 17), ~tonic + (~di * 18),
						~tonic + (~di * 19),
						~tonic + (~di * 20), ~tonic + (~di * 21), ~tonic + (~di * 22)].midicps
				);
				(
					~key = [~tuning[0], ~tuning[3], ~tuning[7], ~tuning[10], ~tuning[17]];
				);

				~sec1.();
				wait(50 * ~tr);
				~sec2.();
				wait(50 * ~tr);
				~sec3.();
				wait(25 * ~tr);
				~sec4.();
				wait(25 * ~tr);
				~sec5.();
				wait(25 * ~tr);
				~sec6.();
				wait(25 * ~tr);
				~sec7.();
				wait(50 * ~tr);
				~sec8.();
				wait(25 * ~tr);
		}}));
	}

	*playTrack {
		Tdef(\track).play;
	}

	*animation {

		(
			~w = Window("animation", Rect(700, 80, 400, 400)).front.alwaysOnTop = true;

			~u = UserView(~w, Rect(0, 0, 400, 400)).background = Color.black;

			~u.drawFunc_({



				Pen.strokeColor_(Color(0.5, (3 * ~snareSig).clip2(0.99), (~bassSig * 3).clip2(0.99)));
				Pen.fillColor_(Color((3 * ~bassSig).clip2(0.99), (~kickSig * 5).clip2(0.99), 0.5));
				Pen.width_(2 + (~snareSig * 50));
				Pen.moveTo((165 + (~kickSig * 500)).clip2(200)@(180 - (~bassSig * 300)).clip2(350));
				Pen.lineTo((235 - (~snareSig * 2500).clip2(100))@(180 + (~synthSig * 350)).clip2(350));
				Pen.lineTo((175 + (~synthSig * 1000).clip2(300))@(230 - (~kickSig * 1500).clip2(300)));
				Pen.lineTo((200 - (~bassSig * 100)).clip2(350)@(152.5 - (~snareSig * 500).clip2(350)));
				Pen.lineTo((225 - (~synthSig * 800)).clip2(225)@(230 - (~synthSig * 500)).clip2(400));
				Pen.lineTo((165 + (~kickSig * 500)).clip2(200)@(180 - (~bassSig * 300)).clip2(350));

				Pen.fillStroke;

				Pen.strokeColor_(Color(~bassSig.clip2(0.99), (~bassFreq * 0.0025).clip2(0.99), ~bassAmp.clip2(0.99)));
				Pen.fillColor_(Color(~bassEnv.clip2(0.99), (~kickSig * 0.5).clip2(0.99), (~synthFreq * 0.0025).clip2(0.99)));
				Pen.width_(~bassSig * 50);

				Pen.moveTo((80 + (~bassEnv * 10)).clip2(110)@(280 + (~bassSig * 100)).clip2(320));
				Pen.lineTo((120 - (~bassFreq * 0.07))@(280 + (~bassEnv * 80)).clip2(320));
				Pen.lineTo((120 - (~bassAmp * 40))@(320 - (~bassSig * 200)));
				Pen.lineTo((80 + (~bassSig * 100)).clip2(120)@(320 - (~bassAmp * 20)));
				Pen.lineTo((80 + (~bassEnv * 10)).clip2(110)@(280 + (~bassSig * 100)).clip2(320));
				Pen.fillStroke;

				Pen.strokeColor_(Color(0.2, ~synthSig.clip2(0.99), (~synthFreq * 0.00005).clip2(0.99)));
				Pen.fillColor_(Color(~synthEnv.clip2(0.99), ~synthAmp.clip2(0.99), (~kickSig * 0.5).clip2(0.99)));

				Pen.width_(~synthSig * 60);

				Pen.moveTo((80 + (~synthEnv * 10)).clip2(110)@(80 + (~synthSig * 100)).clip2(320));
				Pen.lineTo((120 - (~synthFreq * 0.0035))@(80 + (~synthEnv * 80)).clip2(320));
				Pen.lineTo((120 - (~synthAmp * 40))@(120 - (~synthSig * 200)));
				Pen.lineTo((80 + (~synthSig * 100)).clip2(120)@(120 - (~synthAmp * 20)));
				Pen.lineTo((80 + (~synthEnv * 10)).clip2(110)@(80 + (~synthSig * 100)).clip2(320));
				Pen.fillStroke;

				Pen.strokeColor_(Color((~kickAmp * 0.3).clip2(0.99), (~kickSig * 2).clip2(0.99), (~kickEnv).clip2(0.99)));
				Pen.fillColor_(Color((~kickAmp * 0.2).clip2(0.99), ~kickSig.clip2(0.99), (~synthFreq * 0.00025).clip2(0.99)));
				Pen.width_(~kickSig * 100);

				Pen.moveTo((280 + (~kickEnv * 10)).clip2(320)@(80 + (~kickAmp * 100)).clip2(320));
				Pen.lineTo((320 - (~kickSig * 0.0035))@(80 + (~kickEnv * 80)).clip2(320));
				Pen.lineTo((320 - (~kickAmp * 40))@(120 - (~kickSig * 200)));
				Pen.lineTo((280 + (~kickEnv * 100)).clip2(320)@(120 - (~kickAmp * 20)));
				Pen.lineTo((280 + (~kickEnv * 10)).clip2(320)@(80 + (~kickAmp * 100)).clip2(320));
				Pen.fillStroke;

				Pen.strokeColor_(Color((~snareEnv * 0.9).clip2(0.99), (~snareSig * 2).clip2(0.99), (~snareAmp * 0.4).clip2(0.99)));
				Pen.fillColor_(Color((~snareEnv * 0.3).clip2(0.99), (~snareAmp * 0.8).clip2(0.99), (~bassFreq * 0.01).clip2(0.99)));
				Pen.width_(~snareSig * 30);

				Pen.moveTo((280 + (~snareEnv * 10)).clip2(320)@(280 + (~snareAmp * 50)).clip2(320));
				Pen.lineTo((320 - (~snareSig * 0.0035))@(280 + (~snareEnv * 80)).clip2(320));
				Pen.lineTo((320 - (~snareAmp * 10))@(320 - (~snareSig * 50)));
				Pen.lineTo((280 + (~kickEnv * 100)).clip2(320)@(320 - (~snareAmp * 20)));
				Pen.lineTo((280 + (~snareEnv * 10)).clip2(320)@(280 + (~snareAmp * 50)).clip2(320));
				Pen.fillStroke;



			});

			~u.frameRate = 13;
			~u.animate_(true);
		);
	}

	*play {
		Task({
			this.init;
			wait(10);
			this.createBuses;
			wait(2);
			this.defFuncs;
			wait(2);
			this.defTrack;
			wait(2);
			this.playTrack;
			wait(4);
			this.animation;
		}).play(AppClock);
	}

	*playSound {
		Task({
			this.init;
			wait(10);
			this.createBuses;
			wait(2);
			this.defFuncs;
			wait(2);
			this.defTrack;
			wait(2);
			this.playTrack;
		}).play(AppClock);
	}



}

Livestream35 : Livestream {


	*play {
		this.playSound;
		this.animation;
	}


	*playSound {



		Livestream35.nInit;


		if(~busMade35.isNil){
			~delayBus = Bus.audio(Server.local, 2);
			~reverbBus = Bus.audio(Server.local, 2);
			~bassBus = Bus.audio(Server.local, 2);
			~synthBus = Bus.audio(Server.local, 2);
			~drumBus = Bus.audio(Server.local, 2);

		};

		~tonic = 51;
		~di = 12/23;
		~edo23 = [~tonic, ~tonic + ~di, ~tonic + (~di * 2), ~tonic + (~di * 3), ~tonic + (~di * 4),
			~tonic + (~di * 4), ~tonic + (~di * 5), ~tonic + (~di * 6), ~tonic + (~di * 7),
			~tonic + (~di * 8), ~tonic + (~di * 9), ~tonic + (~di * 10), ~tonic + (~di * 11),
			~tonic + (~di * 12), ~tonic + (~di * 13), ~tonic + (~di * 14), ~tonic + (~di * 15),
			~tonic + (~di * 16), ~tonic + (~di * 17), ~tonic + (~di * 18), ~tonic + (~di * 19),
			~tonic + (~di * 20), ~tonic + (~di * 21), ~tonic + (~di * 22)];

		~key = [~edo23[0], ~edo23[3], ~edo23[5], ~edo23[8], ~edo23[11], ~edo23[14], ~edo23[19], ~edo23[21]].midicps;

		~fr = rrand(0.9, 1.5);


		(SynthDef.new(\bass, {
			var env, pEnv, mod, sig, send, freq;
			env = Env.perc(\atk.kr(0.01), \dec.kr(0.2), \amp.kr(1), \curve.kr(-4.0)).kr(2);
			pEnv = Env.perc(0.001, 0.05, 1).kr;
			mod = SinOsc.ar(\freq.kr(440) * \r.kr(1.5), 0, \mmul.kr(1)) * env;
			sig = GeneRand.ar(\freq.kr * [0.5, 0.5, 1.5, 1] + (mod * 20) + (LocalIn.ar * 40) + (pEnv * \freq.kr)).sum * 0.4 * \mul.kr(1);
			sig = sig.blend(Saw.ar(\freq.kr + (mod * 20) + (LocalIn.ar * 40) + (pEnv * \freq.kr), \mul.kr), 0.3);
			sig = sig.blend(sig * GeneRand.ar(\freq.kr * (0.125 * 0.125 * 0.35), \mul.kr * 5) * Pulse.ar(\freq.kr * 0.05, \mul.kr * 4), 0.2);
			sig = sig.blend(sig * GeneRand.ar(\freq.kr * 0.5 + (pEnv * \freq.kr)) * \mul.kr, 0.3);
			sig = RLPF.ar(sig, \lp.kr(1000) + LFNoise2.ar(LFNoise2.ar(10).abs, 3000).abs, (0.175 + LFNoise2.ar(0.3, 0.8).abs).clip2(0.99));
			sig = sig * 0.3 * env;
			sig = Clip.ar(sig * 2.8, -0.35, 0.35);
			sig = RLPF.ar(sig * 1.5, 100 + (env * 450), 0.37);
			sig = HPF.ar(sig, 40);
			sig = sig * 0.7;
			LocalOut.ar(sig);
			sig = Pan2.ar(sig, \pan.kr(0));
			send = Impulse.ar(30);
			freq = \freq.kr;
			SendReply.ar(send, '/bassSig', sig);
			SendReply.ar(send, '/bassEnv', env);
			SendReply.ar(send, '/bassFreq', freq);
			Out.ar(\out.kr(0), sig);
		}).add;
		);

		(SynthDef.new(\bass2, {
			var env, sig, mod, send, freq;
			env = Env.perc(\atk.kr(0.01), \dec.kr(1), \amp.kr(1), \curve.kr(-4.0)).kr(2);
			sig = SinOsc.ar(\freq.kr(440), 0, \mul.kr(1));
			mod = Saw.ar(28 + [SinOsc.ar(2, 0, 20), 0, 0, 0], \mul.kr(1)).sum;
			sig = sig.blend(GeneRand.ar(\freq.kr, \mul.kr), 0.2);
			sig = sig * mod * env * 0.875;
			sig = Pan2.ar(sig, \pan.kr(0));
			send = Impulse.ar(30);
			freq = \freq.kr;
			SendReply.ar(send, '/bass2Sig', sig);
			SendReply.ar(send, '/bass2Env', env);
			SendReply.ar(send, '/bass2Freq', freq);
			Out.ar(\out.kr(0), sig);
		}).add;
		);

		(SynthDef.new(\kick, {
			var env, sig, send;
			env = Env.perc(\atk.kr(0.01), \dec.kr(0.1), \amp.kr(1), \curve.kr(-4.0)).kr(2);
			sig = SinOsc.ar(20 + (env * 200) + (LocalIn.ar * 100), 0, \mul.kr(1)) * env;
			sig = sig.softclip;
			LocalOut.ar(sig);
			sig = Clip.ar(sig, -0.6, 0.6);
			sig = Pan2.ar(sig, \pan.kr(0));
			send = Impulse.ar(30);
			SendReply.ar(send, '/kickSig', sig);
			SendReply.ar(send, '/kickEnv', env);
			Out.ar(\out.kr(0), sig);
		}).add;
		);

		(SynthDef.new(\snare, {
			var env, sig, send;
			env = Env.perc(\atk.kr(0.01), \dec.kr(0.1), \amp.kr(1), \curve.kr(-4.0) * 3).kr(2);
			sig = SinOsc.ar(450 + (env * 100) + (LocalIn.ar * 2000) + WhiteNoise.ar(900), 0, \mul.kr(1)) * env * 0.885;
			sig = HPF.ar(sig * 1.1, 500);
			sig = sig.blend(HPF.ar(WhiteNoise.ar, 1000) * env, 0.2);
			LocalOut.ar(sig);
			sig = Pan2.ar(sig, \pan.kr(0));
			send = Impulse.ar(30);
			SendReply.ar(send, '/snareSig', sig);
			SendReply.ar(send, '/snareEnv', env);
			Out.ar(\out.kr(0), sig);
		}).add;
		);

		(SynthDef.new(\hat, {
			var env, sig, send;
			env = Env.perc(\atk.kr(0.01), \dec.kr(0.1) * 0.7, \amp.kr(1), \curve.kr(-4.0)).kr(2);
			sig = Saw.ar(327, \mul.kr(1)).blend(Saw.ar(332.5, \mul.kr), 0.5);
			sig = sig.blend(Pulse.ar(331, 0.5, \mul.kr).blend(Pulse.ar(334, 0.4, \mul.kr), 0.5), 0.5);
			sig = HPF.ar(sig.blend(sig * WhiteNoise.ar, 0.2), 3000 + (env * 2000));
			LocalOut.ar(sig);
			sig = Clip.ar(sig * 3, -0.2, 0.2) * 2.25 * env;
			sig = Pan2.ar(sig, \pan.kr(0));
			send = Impulse.ar(30);
			SendReply.ar(send, '/hatSig', sig);
			SendReply.ar(send, '/hatEnv', env);
			Out.ar(\out.kr(0), sig);
		}).add;
		);

		(SynthDef.new(\pad, {
			var env, mEnv, sig, send, freq;
			env = Env.perc(\atk.kr(2), \dec.kr(3), \amp.kr(1), 0).kr(2);
			mEnv = Env.perc(\atk.kr(2) * 0.95, \dec.kr(3) * 0.8, 1, 0).kr(2);
			sig = GeneRand.ar(\freq.kr(440) * [1, 1.25] + (In.ar(~bassBus, 2).sum * (1100 + LFNoise2.ar(0.06, 400)) * mEnv)).sum * \mul.kr(1);
			sig = sig.blend(SinOsc.ar(\freq.kr * [1.25, 2, 2.5, 3.25] + (sig * 30 * mEnv), 0, \mul.kr).sum, 0.2);
			sig = sig.blend(Saw.ar(\freq.kr * [0.5, 1.25] + (In.ar(~bassBus, 2).sum * (1100 + LFNoise2.ar(0.06, 400)) * mEnv), \mul.kr).sum * 0.4, 0.005);

			sig = LPF.ar(sig, 500 + (env * 3500));
			sig = HPF.ar(sig, 1000 + (env * 800));
			sig = sig.blend(SinOsc.ar(\freq.kr + (sig * 60 * mEnv) * [1, 1.25], 0, \mul.kr) + (sig * mEnv * 0.3), 0.2) * 0.5;
			sig = sig.blend(sig * GeneRand.ar(SinOsc.ar(0.9, LFNoise0.ar.abs.clip2(0.9), 4.5, 1).abs) * 2.5, 0.3);
			sig = sig.blend(sig * In.ar(~bassBus, 2).sum.neg, 0.221 * mEnv);
			sig = HPF.ar(sig, 600);
			sig = LPF.ar(sig, 2000);
			sig = sig * 0.725;
			sig = LPF.ar(sig, 3000);
			sig = HPF.ar(sig, 50);
			sig = HPF.ar(sig, 200);
			sig = Splay.ar(sig * env, \spread.kr(3));
			send = Impulse.ar(30);
			freq = \freq.kr;
			SendReply.ar(send, '/padSig', sig);
			SendReply.ar(send, '/padEnv', env);
			SendReply.ar(send, '/padFreq', freq);
			Out.ar(\out.kr(0), sig);
		}).add;
		);


		(SynthDef.new(\pluck, {
			var env, pEnv, mod, sig, send, freq;
			env = Env.perc(\atk.kr(0.01), \dec.kr(0.5), \amp.kr(1), \curve.kr(-4.0)).kr(2);
			pEnv = Env.perc(0.001, 0.05, 1).kr;
			mod = Pulse.ar(\freq.kr(440) * \r.kr(1.5) + (pEnv * \freq.kr), 0.5, \mmul.kr(1));
			sig = Saw.ar(\freq.kr + (mod * 50 * env) + (pEnv * \freq.kr), \mul.kr(1));
			sig = sig.blend(SinOsc.ar(\freq.kr * [2, 0.5, 2, 0.5, 2.5] + (mod * 50 * env), 0, \mul.kr).sum, 0.08);
			sig = LPF.ar(FreeVerb.ar(sig, 0.5, 1), 2600);
			sig = sig * env;
			sig = Pan2.ar(sig * 0.65, \pan.kr(0));
			send = Impulse.ar(30);
			freq = \freq.kr;
			SendReply.ar(send, '/pluckSig', sig);
			SendReply.ar(send, '/pluckEnv', env);
			SendReply.ar(send, '/pluckFreq', freq);
			Out.ar(\out.kr(0), sig);
		}).add;
		);


		(OSCdef(\bassSig, {
			arg sig;
			~bassSig = sig[3];

		}, '/bassSig'));

		(OSCdef(\bassEnv, {
			arg env;
			~bassEnv = env[3];

		}, '/bassEnv'));

		(OSCdef(\bassFreq, {
			arg freq;
			~bassFreq = freq[3];
			6
		}, '/bassFreq'));

		(OSCdef(\bass2Sig, {
			arg sig;
			~bass2Sig = sig[3];

		}, '/bass2Sig'));

		(OSCdef(\bass2Env, {
			arg env;
			~bass2Env = env[3];

		}, '/bass2Env'));

		(OSCdef(\bass2Freq, {
			arg freq;
			~bass2Freq = freq[3];
		}, '/bass2Freq'));

		(OSCdef(\padSig, {
			arg sig;
			~padSig = sig[3];

		}, '/padSig'));

		(OSCdef(\padEnv, {
			arg env;
			~padEnv = env[3];

		}, '/padEnv'));

		(OSCdef(\padFreq, {
			arg freq;
			~padFreq = freq[3];

		}, '/padFreq'));

		(OSCdef(\pluckSig, {
			arg sig;
			~pluckSig = sig[3];

		}, '/pluckSig'));

		(OSCdef(\pluckEnv, {
			arg env;
			~pluckEnv = env[3];

		}, '/pluckEnv'));

		(OSCdef(\pluckFreq, {
			arg freq;
			~pluckFreq = freq[3];

		}, '/pluckFreq'));

		(OSCdef(\kickSig, {
			arg sig;
			~kickSig = sig[3];

		}, '/kickSig'));

		(OSCdef(\kickEnv, {
			arg env;
			~kickEnv = env[3];

		}, '/kickEnv'));


		(OSCdef(\snareSig, {
			arg sig;
			~snareSig = sig[3];

		}, '/snareSig'));

		(OSCdef(\snareEnv, {
			arg env;
			~snareEnv = env[3];

		}, '/snareEnv'));


		(OSCdef(\hatSig, {
			arg sig;
			~hatSig = sig[3];

		}, '/hatSig'));

		(OSCdef(\hatEnv, {
			arg env;
			~hatEnv = env[3];

		}, '/hatEnv'));




		(Ndef(\bassFX, {
			var in;
			in = In.ar(~bassBus, 2);
			in = in.blend(DelayN.ar(FreeVerb.ar(LPF.ar(in, 600), 1, 0.65, 0.8), 0.06, 0.06), 0.125);
			in = in.blend(DelayN.ar(FreeVerb.ar(BPF.ar(in, 800), 1, 0.886, 0.8), 0.07, 0.07), 0.255);
			in = in.blend(DelayN.ar(FreeVerb.ar(BPF.ar(in, 1100, 0.7), 1, 0.9, 0.8), 0.085, 0.085), 0.19);
			in = in.blend(BPF.ar(FreeVerb.ar(HPF.ar(in, 2000), 1, 0.9, 0.7), 1800, 0.05), 0.05);
		}));

		(Ndef(\synthFX, {
			var in;
			in = In.ar(~synthBus, 2);
			in = in.blend(DelayN.ar(in, 0.5, 0.5), 0.1);
			in = in.blend(DelayN.ar(HPF.ar(in, 2000), 0.5, 0.5), 0.04);
			in = in.blend(DelayN.ar(LPF.ar(in, 500), 0.5, 0.5), 0.025);

			in = in.blend(DelayN.ar(FreeVerb.ar(LPF.ar(in, 1600), 1, 0.95, 0.7), 0.1, 0.1), 0.25);
			in = in.blend(DelayN.ar(FreeVerb.ar(HPF.ar(in, 1800), 1, 0.986, 0.8), 0.11, 0.11), 0.2);
			in = FreeVerb.ar(in, 0.6, 0.75, 0.5);
			in = LPF.ar(in * 1.5, 3000);
			in = Clip.ar(in, -0.5, 0.5);

		}));



		(Pdef(\bass, Pbind(
			\instrument, \bass,
			\dur, Pseq([0.33, 0.33, 0.34, 0.25, 0.25, 0.125, 0.125, 0.125, 0.125, 0.33, 0.33, 0.34], inf),
			\freq, Prand(~key, inf) * Prand([0.25, 0.5, 4, 0.5, 0.5, 0.25, 0.5], inf) * ~fr,
			\dec, Pseq([0.05, 0.1, 0.2, 0.4, 0.8, 2, 0.3, 0.2, 0.1, 0.05, 2, 0.2, 0.1, 0.05, 2, 0.1, 0.1, 0.1, 0.1, 3.5], inf) * Pwhite(0.7, 1.05, inf),
			\amp, 1,
			\r, Pseq([0.25, 0.125, 0.5, 0.75, 1, 1.5, 1.5, 1.5, 2.5, 2.25, 2.75, 3.25], inf) * Prand([1, 2], inf),
			\mmul, Pwhite(0.1, 10, inf),
			\mul, Pseq([0.65, 0.55], inf),
			\pan, Pseq([-0.3, 0.3, 0.1], inf),
			\lp, Pwhite(200, 3000, inf),
			\curve, Pwhite(-0.1, -9.0, inf),

			\out, ~bassBus



		)));

		(Pdef(\pad, Pbind(
			\instrument, \pad,
			\dur, Pseq([12, 6, 3, 3], inf),
			\freq, Pseq([[~key[3], ~key[7]], [~key[2], ~key[6]], [~key[0], ~key[1], ~key[5]], [~key[0], ~key[3], ~key[5]], [~key[0], ~key[7]], [~key[0], ~key[5]], [~key[2], ~key[5]], [~key[3], ~key[5]], [~key[1], ~key[6]]], inf) * Prand([2, 2, 4], inf) * ~fr,
			\amp, 0.85,
			\atk, Pseq([4, 2, 1.5, 1.5], inf),
			\dec, Pseq([9, 4.5, 3, 3], inf),
			\spread, Prand([2, 3, 5, 7, 8, 9, 10, 11], inf),
			\mul, Pseq([0.35, 0.37, 0.38, 0.39, 0.4, 0.39, 0.38, 0.37], inf),
			\out, Pseq([~synthBus, ~bassBus, ~synthBus], inf)

		)));

		(Pdef(\pluck, Pbind(
			\instrument, \pluck,
			\amp, 1,
			\dec, Pwhite(0.1, 0.3, inf),
			\dur, Pseq([0.125, 0.125, 0.25, 0.5, 0.5, 0.5, 1], inf),
			\mul, 0.8,
			\pan, Pwhite(-0.3, 0.3, inf),
			\atk, Pwhite(0.01, 0.045, inf),
			\freq, Pseq([~key[0], ~key[2], ~key[1], ~key[0], ~key[1], ~key[2], Prand(~key, 1), ~key[4], ~key[5], ~key[4], Prand(~key, 2), ~key[2], ~key[4], ~key[6], ~key[4], ~key[2], ~key[1]], inf) * Prand([4, 4, 4, 8, 8, 2], inf) * ~fr,


			\out, Pseq([~synthBus, ~bassBus], inf)

		)));

		(Pdef(\arp, Pbind(
			\instrument, \pluck,
			\amp, 1,
			\dec, Pwhite(0.1, 0.3, inf),
			\dur, Pseq([Pseq([0.125], 24), Pseq([0.25], 12)], inf) ,
			\mul, 0.8,
			\pan, Pwhite(-0.3, 0.3, inf),
			\atk, Pwhite(0.01, 0.045, inf),
			\freq, Pseq([~key[0], ~key[1], ~key[3], ~key[5], ~key[3], ~key[1], ~key[2], ~key[4], ~key[1], ~key[4], ~key[2], ~key[1], ~key[4], ~key[2], ~key[1], ~key[0], ~key[1], ~key[2]], inf) * 16 * ~fr,


			\out, Pseq([~synthBus, ~bassBus], inf)

		)));




		(~sec1 = {Task({
			Ndef(\bassFX).play;
			Ndef(\synthFX).play;



			Pdef(\bass).stop;
			Pdef(\drums).stop;
			Pdef(\pad).stop;
			Pdef(\pluck).stop;
			Pdef(\arp).stop;
			Pdef(\drums).stop;
			Ndef(\noise).free;
			Ndef(\brownNoise).free;


			Pdef(\pad).play;

			Ndef(\brownNoise, {
				var noise;
				noise = BrownNoise.ar(0.0045);
				Out.ar(~bassBus, noise ! 2);
			}).play;


			wait(12);

			Ndef(\noise, {
				var noise;
				noise = BrownNoise.ar(0.02);
				noise = RLPF.ar(noise, SinOsc.ar(LFNoise2.ar(2, 0.2).abs, 0, 8000).abs, 0.3);
				noise = RHPF.ar(noise, SinOsc.ar(LFNoise2.ar(2, 0.2).abs, 0, 3000).abs, 0.3);
				noise = Pan2.ar(noise, LFNoise2.ar(LFNoise2.ar(0.2, 1).abs));
				noise = noise.blend(DelayN.ar(noise, 0.1, 0.1), 0.1);
				noise = noise.blend(DelayN.ar(noise, 0.1, 0.1), 0.1);
				noise = noise.blend(DelayN.ar(noise, 0.1, 0.1), 0.1);
				noise = noise.softclip.blend(noise * In.ar(~synthBus, 2).sum * 5, 0.25);
				noise = FreeVerb.ar(noise, 0.7, 0.8, 0.9);
				Out.ar(0, Pan2.ar(noise, LFNoise2.ar(LFNoise2.ar(0.2).abs)));



			}).play;



			Pdef(\bass).play;
			wait(6);

			Pdef(\bass).stop;
			Pdef(\pad).stop;
			Pdef(\bass).play;
			Pdef(\pad).play;
			wait(7);
			Pdef(\pluck).play;
			wait(5);
			Pdef(\bass).stop;
			wait(6);
			Pdef(\arp).play;
			wait(6);
			Pdef(\bass).play;
			Pdef(\pluck).stop;
			Pdef(\pad).stop;
			wait(9);
			Pdef(\pad).play;
			Pdef(\arp).stop;
			wait(12);
			Pdef(\pad).stop;
			Ndef(\noise).stop;
			wait(6);
			Pdef(\bass).stop;


		}).play;
		});

		(~sec2 = {
			Task({

				Ndef(\drumFX, {
					var in;
					in = In.ar(~drumBus, 2);
					in = in.softclip;
					in = in.blend(DelayN.ar(HPF.ar(in), 0.5, 0.5), 0.1125);
					in = in.blend(DelayN.ar(in, 0.25, 0.25), 0.08);
					in = in.blend(DelayN.ar(in, 0.125, 0.125), 0.045);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 200, 0.5), 1, 0.3, 0.2), 0.0125);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 400, 0.5), 1, 0.3, 0.2), 0.0125);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 600, 0.5), 1, 0.3, 0.2), 0.025);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 800, 0.5), 1, 0.4, 0.2), 0.025);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1000, 0.5), 1, 0.4, 0.2), 0.035);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1200, 0.5), 1, 0.4, 0.2), 0.035);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1400, 0.5), 1, 0.5, 0.2), 0.045);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1600, 0.5), 1, 0.5, 0.2), 0.045);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1800, 0.5), 1, 0.6, 0.2), 0.05);
				}).play;



				Ndef(\bassFX).play;
				Ndef(\synthFX).play;
				Ndef(\brownNoise).play;


				Pdef(\pad, Pbind(
					\instrument, \pad,
					\dur, 1.5,
					\amp, 1,
					\atk, 1.25,
					\dec, 0.5,
					\mul, 0.2,
					\freq, Pseq([[~key[0], ~key[3]], [~key[1], ~key[5]], [~key[3], ~key[5]], [~key[4], ~key[6]], [~key[1], ~key[4]]], inf) * 4 * ~fr,
					\out, ~synthBus

				));

				Pdef(\bass, Pbind(
					\instrument, \bass,
					\amp, 1,
					\mul, Pseq([0.4, 0.5, 0.6, 0.7, 0.025, 0.05, 0.1, 0.5, 0.4], inf),
					\freq, Prand(~key, inf) * Prand([0.25, 0.5, 1], inf) * ~fr,
					\dur, Pseq([0.25, 0.25, 0.25, 0.25, 1, 0.5, 0.125, 0.125, 0.125, 0.125], inf),
					\dec, Pwhite(0.1, 1.3, inf),
					\r, 21,
					\pan, Pseq([0.3, 0.15, 0, -0.15, -0.3, -0.5, -0.7, -0.5, 0.3, -0.15, 0, 0.15, 0.3, 0.5, 0.7, 0.8, 0.7, 0.5], inf),
					\mmul, Pseq([Pwhite(0.05, 1.0, 3), Pwhite(0.5, 2.5, 5), Pwhite(2.0, 5.0, 10), Pwhite(3.0, 15.0, 15), Pwhite(12.0, 25.0, 20), Pwhite(25.0, 50.0, 25), 50, 50, 50, 50, 50], inf),
					\out, Prand([~bassBus, ~synthBus], inf)
				));

				Pdef(\pluck, Pbind(
					\instrument, Prand([\pluck, \pad, \bass], inf),
					\dur, Pseq([0.125, 0.125, Prand([Pseq([0.125, 0.125], 1), 0.25], 1), 0.25, 0.25, 0.25, 0.25, Prand([0.5, Pseq([0.25, 0.25], 1), Pseq([0.25, 0.125, 0.125], 1)], 1), Prand([1, Pseq([0.5], 2), Pseq([0.25], 4), Pseq([0.5, 0.25, 0.5], 1), Pseq([0.25, 0.25, 0.25, 0.125, 0.125], 1)], 1)], inf),
					\amp, 1,
					\atk, 0.01,
					\dec, 0.2,
					\mul, 0.5,
					\mmul, 3,
					\r, 3,
					\pan, -0.05,
					\freq, Prand(~key, inf) * 8 * ~fr,
					\out, Prand([~bassBus, ~synthBus], inf)
				));

				Pdef(\drums, Pbind(
					\instrument, Pseq([\kick, \kick, \hat, \snare, \kick, \hat, \hat, \snare, \kick, \hat, \snare, \hat, \kick, \kick, \snare, \hat, Prand([\kick, \hat, \snare], 24)], inf),
					\dur, Pseq([0.125, 0.125, 0.25], inf),
					\amp, 1,
					\pan, Pwhite(-0.1, 0.1, inf),
					\mul, Pseq([0.0, 0.0, 0.0, 0.01, 0.03, 0.05, 0.06, 0.065, 0.07, 0.075, 0.08, 0.085, 0.09, 0.1, 0.125, 0.15, 0.2, 0.25, 0.3, Pseq([0.35], inf)], 1),
					\dec, Pseq([0.2, 0.2, 0.1, 0.05], inf) * Pwhite(1.0, 1.5, inf),
					\out, ~drumBus
				));



				Pdef(\bass).stop;
				Pdef(\arp).stop;
				Pdef(\pad).stop;
				Pdef(\pluck).stop;
				Ndef(\noise).free;
				Pdef(\pad).play;

				wait(6);

				Ndef(\noise).play;
				wait(6);
				Pdef(\bass).play;
				wait(12);
				Pdef(\pad).stop;
				wait(3);
				Pdef(\pluck).play;
				wait(12);
				Pdef(\pad).play;
				wait(6);
				Pdef(\bass).stop;
				wait(12);
				Pdef(\bass).play;
				wait(6);
				Pdef(\pad).stop;
				wait(6);
				Pdef(\pluck).stop;
				wait(12);
				Pdef(\drums).play;
				wait(18);
				Pdef(\bass).stop;
				Pdef(\noise).free;
				wait(3);
				Pdef(\pluck).play;
				wait(3);
				Pdef(\pad).play;
				wait(12);
				Pdef(\pad).stop;
				Pdef(\bass).play;
				wait(12);
				Pdef(\pluck).stop;
				wait(6);
				Ndef(\noise).play;
				wait(1);
				Ndef(\brownNoise).free;
				wait(1);
				Ndef(\brownNoise).play;
				wait(1);
				Ndef(\brownNoise).free;
				wait(1);
				Ndef(\brownNoise).play;
				wait(1);
				Ndef(\brownNoise).free;

				Ndef(\drumFX).fadeTime_(10);
				Ndef(\drumFX, {
					var in;
					in = In.ar(~drumBus, 2);
					in = in.softclip;
					in = in.blend(DelayN.ar(HPF.ar(in), 0.5, 0.5), 0.1125);
					in = in.blend(DelayN.ar(in, 0.25, 0.25), 0.08);
					in = in.blend(DelayN.ar(in, 0.125, 0.125), 0.045);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 200, 0.5), 1, 0.3, 0.2), 0.0125);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 400, 0.5), 1, 0.3, 0.2), 0.0125);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 600, 0.5), 1, 0.3, 0.2), 0.025);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 800, 0.5), 1, 0.4, 0.2), 0.025);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1000, 0.5), 1, 0.4, 0.2), 0.035);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1200, 0.5), 1, 0.4, 0.2), 0.035);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1400, 0.5), 1, 0.5, 0.2), 0.045);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1600, 0.5), 1, 0.5, 0.2), 0.045);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1800, 0.5), 1, 0.6, 0.2), 0.05);
					in = RLPF.ar(in, LFNoise2.ar(0.31, 5000).abs + 200, 0.3);
					in = RHPF.ar(in, LFNoise2.ar(0.14, 2000, 0.6).abs);
				});


				wait(1);
				Ndef(\brownNoise).play;
				wait(1);
				Ndef(\brownNoise).free;
				wait(1);
				Ndef(\brownNoise).play;
				wait(1);
				Ndef(\brownNoise).free;
				wait(30);
				Pdef(\bass).stop;
				Pdef(\drums).stop;
				wait(6);
				Ndef(\brownNoise).play;

				Ndef(\drumFX, {
					var in;
					in = In.ar(~drumBus, 2);
					in = in.softclip;
					in = in.blend(DelayN.ar(HPF.ar(in), 0.5, 0.5), 0.1125);
					in = in.blend(DelayN.ar(in, 0.25, 0.25), 0.08);
					in = in.blend(DelayN.ar(in, 0.125, 0.125), 0.045);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 200, 0.5), 1, 0.3, 0.2), 0.0125);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 400, 0.5), 1, 0.3, 0.2), 0.0125);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 600, 0.5), 1, 0.3, 0.2), 0.025);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 800, 0.5), 1, 0.4, 0.2), 0.025);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1000, 0.5), 1, 0.4, 0.2), 0.035);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1200, 0.5), 1, 0.4, 0.2), 0.035);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1400, 0.5), 1, 0.5, 0.2), 0.045);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1600, 0.5), 1, 0.5, 0.2), 0.045);
					in = in.blend(FreeVerb.ar(BPF.ar(in, 1800, 0.5), 1, 0.6, 0.2), 0.05);
				});





			}).play;
		});


		(~sec3 = {

			Ndef(\synthFX).play;


			Pdef(\pad1, Pbind(
				\instrument, \pad,
				\amp, 1,
				\mul, 0.2,
				\freq, Prand(~edo23.midicps, inf) * Prand([1, 2, 4, 8], inf),
				\out, ~synthBus
			));
			Pdef(\pad2, Pbind(
				\instrument, \pad,
				\amp, 1,
				\dur, 1.5,
				\mul, 0.2,
				\freq, Prand(~edo23.midicps, inf) * Prand([1, 2, 4, 8], inf),
				\out, ~synthBus
			));
			Pdef(\pad3, Pbind(
				\instrument, \pad,
				\amp, 1,
				\dur, 3,
				\mul, 0.2,
				\freq, Prand(~edo23.midicps, inf) * Prand([1, 2, 4, 8], inf),
				\out, ~synthBus
			));

			Pdef(\pad4, Pbind(
				\instrument, \pluck,
				\amp, 1,
				\dur, Prand([1, Pseq([0.5, 0.5], 1), Pseq([0.5, 0.25, 0.25], 1), Pseq([0.25], 4)], inf),
				\mul, 0.3,
				\freq, Prand(~edo23.midicps, inf) * Prand([1, 2, 4, 8], inf),
				\out, ~synthBus
			));

			Pdef(\pad1).play;
			Pdef(\pad2).play;
			Pdef(\pad3).play;
			Pdef(\pad4).play;
		});

		(~sec4 = {


			Pdef(\pad1).stop;
			Pdef(\pad2).stop;
			Pdef(\pad3).stop;
			Pdef(\pad4).stop;

			Pdef(\pad, Pbind(
				\instrument, \pad,
				\dur, Pseq([15, 15, 6, 9], inf),
				\atk, Pseq([5, 5, 3, 4], inf),
				\dec, Pseq([10, 10, 3, 5], inf),
				\amp, 1,
				\mul, 0.35,
				\freq, Prand([[~key[0], ~key[2]], [~key[1], ~key[3]], [~key[2], ~key[4]], [~key[3], ~key[5]], [~key[4], ~key[6]]], inf) * ~fr * Prand([4, 8], inf),
				\out, ~synthBus
			));

			Pdef(\bass, Pbind(
				\instrument, Pseq([Prand([\bass, \bass2], 1), \bass2, \bass2, \bass2, \bass, \bass2, \bass2, Prand([\bass,\pluck, \bass2], 3)], inf),
				\amp, 1,
				\mul, 0.5,
				\r, 21,
				\mmul, 5,
				\dec, Pseq([1.75, 1], inf),
				\atk, Pseq([0.01, 0.02, 0.04, 0.08, 0.16, 0.32], inf),
				\dur, Pseq([2, 1], inf),
				\freq, Pseq([~key[0], ~key[0], ~key[1], ~key[0], ~key[2], ~key[3], ~key[1], ~key[4], ~key[0]], inf) * Prand([1, 0.5, 0.5, 0.5], inf) * ~fr,
				\out, ~bassBus
			));

			Pdef(\drums, Pbind(
				\instrument, Pseq([\kick, \kick, \snare, \kick, \hat, \hat, \snare, \snare, \hat, \kick, \kick, \kick, \hat, \snare, \hat, \snare, \kick, \kick, \hat, \snare, \kick, \hat, \kick, \snare, \hat, \hat, \snare], inf),
				\amp, 1,
				\mul, 0.35,
				\pan, Pseq([0, 0.3, 0.5, -0.3, -1, 0.5, 0.8, -0.5, -1], inf),
				\dur, Pseq([1, 0.25, 0.25, 0.25, 0.25, 0.25, 0.25, 0.25, 0.25, 1, 0.5, 0.25, 0.25, 0.25, 0.25, 0.5, 1, 0.25, 0.125, 0.125, 0.5, 0.125, 0.125, 0.125, 0.125, 0.25, 0.125, 0.125, 1, 0.5, 0.25, 0.25, 0.25, 0.25, 0.5], inf),
				\out, ~drumBus
			));

			Pdef(\bass).play;
			Pdef(\drums).play;
			Pdef(\pad).play;

		});

		(~sec5 = {
			Pdef(\bass).stop;
			Pdef(\drums).stop;
			Pdef(\pad).stop;
			Pdef(\pluck).stop;
			Pdef(\bass).play;
			Pdef(\drums).play;
			Pdef(\pad).play;
			Pdef(\pluck).play;
		});


		(Tdef(\track, {
			loop{

				~fr = rrand(0.9, 1.5);
				~sec1.();
				wait(70);
				~sec2.();
				wait(189);
				~sec3.();
				wait(30);
				~sec4.();
				wait(90);
				~sec1.();
				wait(70);
				~sec5.();
				wait(210);
				[~sec1, ~sec2, ~sec3, ~sec4, ~sec5].choose.();
				wait(30);
				[~sec1, ~sec2, ~sec3, ~sec4, ~sec5].choose.();
				wait(30);
				[~sec1, ~sec2, ~sec3, ~sec4, ~sec5].choose.();
				wait(30);
				[~sec1, ~sec2, ~sec3, ~sec4, ~sec5].choose.();
				wait(30);
			}

		}));

		Tdef(\track).play;




	}

	*animation {


		(
			LiveWindow().front.alwaysOnTop_(true);

			~l = LiveView.view;
			~bassSig = 0;
			~bassFreq = 0;
			~bassEnv = 0;
			~padSig = 0;
			~padFreq = 100;
			~padEnv = 0;
			~pluckSig = 0;
			~pluckFreq = 0;
			~pluckEnv = 0;
			~bass2Env = 0;
			~bass2Freq = 0;
			~bass2Sig = 0;
			~kickSig = 0;
			~kickEnv = 0;
			~hatEnv = 0;
			~hatSig = 0;
			~snareEnv = 0;
			~snareSig = 0;

			~l.drawFunc_({
				~l.background_(Color(~padEnv.clip2(0.99), ~bass2Env.clip2(0.99), (~pluckFreq * 0.001).clip2(0.99)));
				Pen.moveTo(200@200);
				Pen.lineTo((200 + (~bassSig * 700) + (~bassEnv * 200))@(200 + ((~bassSig.neg * 400) + (~bassEnv * 50))));
				Pen.strokeColor_(Color((~bassFreq * 0.03).clip2(0.99), ~bassEnv.clip2(0.99), ~bassSig.abs.clip2(0.99)));
				Pen.width_((~bassFreq * 0.02).clip2(40));
				Pen.stroke;


				Pen.moveTo((200 + (~bassSig * 700))@(200 + ((~bassSig.neg * 400) + (~bassEnv * 50) )));
				Pen.lineTo((200 + (~padSig.neg * 1700) + (~padEnv * 200.neg)).clip2(400)@(200 + (~padSig * 1700)).clip2(400));
				Pen.strokeColor_(Color((~padFreq * 0.00005).clip2(0.99), ~padEnv.clip2(0.99), ~padSig.abs.clip2(0.99)));
				Pen.width_((~bassFreq * 0.02).clip2(40));
				Pen.stroke;

				Pen.moveTo((200 + (~padSig.neg * 1700) + (~padEnv * 200.neg)).clip2(400)@(200 + (~padSig * 1700)).clip2(400));
				Pen.lineTo((200 + (~pluckSig * 1500)).clip2(400)@(200 + ((~pluckSig.neg * 1500) + (~pluckEnv * 100))).clip2(400));
				Pen.strokeColor_(Color(~pluckEnv.clip2(0.99), ~pluckSig.abs.clip2(0.99), (~pluckFreq * 0.00005).clip2(0.99)));
				Pen.width_((~bassFreq * 0.02).clip2(40));
				Pen.stroke;

				Pen.moveTo((200 + (~pluckSig * 1500)).clip2(400)@(200 + ((~pluckSig.neg * 1500) + (~pluckEnv * 100))).clip2(400));
				Pen.lineTo((200 + (~bass2Sig.neg * 1500)).clip2(400)@(200 + ((~bass2Sig * 1500))).clip2(400));
				Pen.strokeColor_(Color(~bass2Sig.abs.clip2(0.99), (~bass2Freq * 0.00005).clip2(0.99), ~bass2Env.clip2(0.99)));
				Pen.width_((~bassFreq * 0.02).clip2(40));
				Pen.stroke;



				Pen.moveTo((200 + (~bass2Sig.neg * 1500)).clip2(400)@(200 + ((~bass2Sig * 1500))).clip2(400));
				Pen.lineTo((200 + (~kickSig * 1100)).clip2(400)@(200 + ((~kickSig.neg * 1100) + (~kickEnv * 20) )).clip2(400));
				Pen.strokeColor_(Color(~kickSig.abs.clip2(0.99), (~kickEnv * 0.00005).clip2(0.99), ~kickEnv.clip2(0.99)));
				Pen.width_((~bassFreq * 0.02).clip2(40));
				Pen.stroke;

				Pen.moveTo((200 + (~kickSig * 1100)).clip2(400)@(200 + ((~kickSig.neg * 1100) + (~kickEnv * 20))).clip2(400));
				Pen.lineTo((200 + (~snareSig.neg * 1100)).clip2(400)@(200 + ((~snareSig * 1100) )).clip2(400));
				Pen.strokeColor_(Color(~snareSig.abs.clip2(0.99), (~snareEnv * 0.00005).clip2(0.99), ~snareEnv.clip2(0.99)));
				Pen.width_((~bassFreq * 0.02).clip2(40));
				Pen.stroke;

				Pen.moveTo((200 + (~snareSig.neg * 1100)).clip2(400)@(200 + ((~snareSig * 1100) )).clip2(400));
				Pen.lineTo((200 + (~hatSig * 1100)).clip2(400)@(200 + ((~hatSig.neg * 1100) )).clip2(400));
				Pen.strokeColor_(Color(~hatSig.abs.clip2(0.99), (~hatEnv * 0.00005).clip2(0.99), ~hatEnv.clip2(0.99)));
				Pen.width_((~bassFreq * 0.02).clip2(40));
				Pen.stroke;

				Pen.moveTo((200 + (~hatSig * 1100)).clip2(400)@(200 + ((~hatSig.neg * 1100) )).clip2(400));
				Pen.lineTo(200@200);
				Pen.strokeColor_(Color(~bass2Sig.abs.clip2(0.99), (~padEnv * 0.00005).clip2(0.99), ~bassEnv.clip2(0.99)));
				Pen.width_((~bassFreq * 0.02).clip2(40));
				Pen.stroke;


			});

			~l.frameRate_(25);

			~l.animate_(true);


		);
	}




}



LiveWindow {

	classvar window;

	*new {
		^this.window;
	}

	*window {

		if(window.isNil){
			window = Window("LiveWindow", Rect(720, 250, 400, 400)).background_(Color.black);
			window.endFrontAction_({
				window = nil;
				LiveView.view_(nil);
			});
			^window;
		}{
			^window;
		}
	}

	*window_ {
		arg win;
		window = win;
	}



}

LiveView {

	classvar view;

	*new {
		^this.view;

	}

	*view {
		if(view.isNil){
			view = UserView(LiveWindow(), Rect(0, 0, 400, 400));
			^view;

		}{
			^view;
		};

	}

	*view_ {
		arg liveView;
		view = liveView;
	}



}




Livestream41 : Livestream {

	*play {

		//scope bus 14
		var track, tR, root, edo, tuning, scale, a, b, c, d, e, f, g, s, scope;
		s = Server.local;

		track = {
			var drumBool, padBool, cBool, hatBool, snareBool, kickBool, bassBool, changeBool, minorBool, tMul;
			if(~visual.isNil){
				~visual = Bus.audio(s, 2);
			};

			a = rrand(0, 4);
			// b = rrand(0, 4);
			c = rrand(0, 4);
			d = rrand(0, 4);
			e = rrand(0, 4);
			f = rrand(0, 4);
			g = rrand(0, 4);
			tMul = [0.5, 1.0].choose;
			drumBool = rrand(-1, 3);
			padBool = rrand(-1, 3);
			cBool = rrand(-1, 4);
			hatBool = rrand(0, 2);
			snareBool = rrand(0, 2);
			kickBool = rrand(0, 2);
			bassBool = rrand(0, 3);
			changeBool = rrand(-8, 2);
			if((changeBool > 0) || (root.isNil)){
				minorBool = rrand(0, 1);
				root = rrand(49.0, 55.0);
				edo = 38;
				tR = rrand(0.98, 1.75);
				tuning = TuningArray.edo(root, edo);
				if(minorBool > 0){
					scale = [tuning[0], tuning[6], tuning[rrand(9, 10)], tuning[15], tuning[22], tuning[25], tuning[32]];
				}{
					scale = [tuning[0], tuning[6], tuning[12], tuning[15], tuning[22], tuning[29], tuning[35]];
				};
			};
			Buffer.freeAll;


			if(a == 0){
				Ndef(\a, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([Drand([0.25, Dseq([0.125, 0.125], 1)], 1), 0.25, Drand([0.25, Dseq([0.125], 2)], 1), Drand([0.25, Dseq([0.125, 0.125], 1)], 1), 0.5, 0.25, Drand([0.25, Dseq([0.125, 0.125], 1)], 1)], inf) * tR, 0, Dseq([Drand(scale, 3), Drand([scale[4], Drand(scale, 1)], 1), Drand([scale[2], Drand(scale, 1)], 1), Drand([scale[0], Drand(scale, 1)], 1), Drand([scale[2], Drand(scale, 1)], 1), Drand([scale[6], Drand(scale, 1)], 1), Drand([scale[0], Drand(scale, 1)], 1), Drand(scale, 1), Drand([scale[4], Drand(scale, 1)], 1), Drand(scale, Drand([10, 3, 4], 1), Drand([scale[0], Drand(scale, 1)], 1), Drand([scale[1], Drand(scale, 1)], 1), Drand([scale[6], Drand(scale, 1)], 1), Drand([scale[5], Drand(scale, 1)], 1), Drand([scale[0], Drand(scale, 1)], 1), scale[4])], inf)) * 2;
					env = Duty.kr(Dseq([Drand([0.25, Dseq([0.125, 0.125], 1)], 1), 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * 0.5 * tR, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.3, 0.9) * tR, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq * (0.98 + (env * 0.02)));
					sig = LFTri.ar(freq + (sig * 200 * env) * (0.99 + (env * 0.01))).blend(sig, 0.5);
					sig = sig * env;
					sig = LPF.ar(sig, 1000 + (env * 2000));
					sig = sig * 0.4;
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.4, 0.2), 0.7));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.08);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.25 * tR, 0.125 * tR), 0.05);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.125 * tR, 0.125 * tR), 0.05 * 0.5);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025 * 0.5);
					sig = sig * 0.8;
					sig = Limiter.ar(sig * 0.45, 0.8);
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/a', sig);
					sig;


				});
			};

			if(a == 1){
				Ndef(\a, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([Drand([0.25, Dseq([0.125, 0.125], 1)], 1), Drand([0.25, Dseq([0.125, 0.125], 1)], 1), Drand([0.25, Dseq([0.125], 2)], 1), 0.125, 0.125, 0.25, 0.25, 0.125, 0.125, 0.125, 0.125], inf) * tR * 0.5, 0, Dseq([Drand(scale, 3), Drand([scale[2], Drand(scale, 1)], 1), Drand([scale[1], Drand(scale, 1)], 1), scale[0], scale[2], Drand([scale[4], Drand(scale, 1)], 1), scale[0], scale[1], Drand(scale, Drand([2, 3, 5], 1))], inf)) * 4;
					env = Duty.kr(Dseq([Drand([0.25, Dseq([0.125, 0.125], 1)], 1), 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * 0.25 * tR, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.3, 0.9) * tR * 0.5, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq * (0.98 + (env * 0.02)));
					sig = LFTri.ar(freq + (sig * 200 * env) * (0.99 + (env * 0.01))).blend(sig, 0.5);
					sig = sig * env;
					sig = Pulse.ar(freq * 0.5, 0.5).blend(sig, 0.6);
					sig = LPF.ar(sig, 1300 + (env * 1000));
					sig = sig * 0.4;
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.95, 0.2), 0.7));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.08);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.25 * tR, 0.125 * tR), 0.05);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025 * 0.5);
					sig = sig * 0.8;
					sig = FreeVerb.ar(sig, 0.5, 0.5, 0.5);
					sig = Limiter.ar(sig * 0.45, 0.8);
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/a', sig);
					sig;

				});
			};


			if(a == 2){
				Ndef(\a, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([0.25, 0.25, Drand([0.25, Dseq([0.125], 2)], 1), 0.125, 0.125, 0.25, 0.25, 0.125, 0.125, 0.25], inf) * tR, 0, Dseq([Drand(scale, Drand([8, 5, 1], 1)), Drand([scale[4], Drand(scale, 1)], 1), scale[0], scale[2], Drand([scale[3], Drand(scale, 1)], 1), Drand([scale[2], Drand(scale, 1)], 1), scale[1], scale[2], Drand(scale, Drand([2, 1, 5], 1))], inf) * Drand([2, 1, 0.5], inf)) * 2;
					env = Duty.kr(Dseq([0.125, 0.125, 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * 0.25 * tR, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(1.3, 2.5) * tR, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq * (0.98 + (env * 0.02)));
					sig = LFTri.ar(freq + (sig * 200 * env) * (0.99 + (env * 0.01))).blend(sig, 0.5);
					sig = sig * env;
					sig = Pulse.ar(freq * 0.5, 0.5).blend(sig, 0.6);
					sig = Saw.ar(freq).blend(sig, 0.5);
					sig = LPF.ar(sig, 2300 + (env * 1000));
					sig = sig * 0.27;
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.4, 0.2), 0.7));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.08);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.25 * tR, 0.125 * tR), 0.05);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.125 * tR, 0.125 * tR), 0.05 * 0.5);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025 * 0.5);
					sig = sig * 0.8;
					sig = FreeVerb.ar(sig, 0.6, 0.5, 0.5);
					sig = Limiter.ar(sig * 0.45, 0.8);
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/a', sig);
					sig;

				});
			};

			if(a == 3){
				Ndef(\a, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([0.125, 0.125, 0.25, Drand([0.25, Dseq([0.125], 2)], 1), 0.125, 0.125, 0.25, 0.25, 0.5], inf) * tR, 0, Dseq([Drand(scale, Drand([8, 5, 1], 1)), Drand([scale[5], Drand(scale, 1)], 1), Drand([scale[4], Drand(scale, 1)], 1), Drand([scale[1], Drand(scale, 1)], 1), Drand([scale[3], Drand(scale, 1)], 1), Drand(scale, Drand([2, 1, 5], 1))], inf) * Drand([2, 1, 0.5, 0.25, 1, 0.5], inf)) * 4;
					env = Duty.kr(Dseq([0.125, 0.125, 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * tR * 0.5, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.3, 0.5) * tR, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq);
					sig = sig * 0.2 * env;
					sig = LPF.ar(sig, 2000);
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.4, 0.2), 0.7));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.08);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.25 * tR, 0.125 * tR), 0.05);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.125 * tR, 0.125 * tR), 0.05 * 0.5);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025 * 0.5);
					sig = sig * 0.8;
					sig = FreeVerb.ar(sig, 0.4, 0.5, 0.5);
					sig = Limiter.ar(sig * 0.45, 0.8);
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/a', sig);
					sig;

				});
			};


			if(a == 4){
				Ndef(\a, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([0.5, Drand([0.25, Dseq([0.125], 2)], 1), 0.125, 0.125, 0.25, 0.25, 0.5], inf) * tR, 0, Dseq([Drand(scale, Drand([8, 5, 1], 1)), Drand([scale[5], Drand(scale, 1)], 1), Drand([scale[4], Drand(scale, 1)], 1), Drand([scale[1], Drand(scale, 1)], 1), Drand([scale[6], Drand(scale, 1)], 1), scale[0], scale[1], scale[3], Drand(scale, Drand([2, 1, 5], 1))], inf) * Drand([2, 1, 0.5, 0.25, 1, 0.5], inf)) * 2;
					env = Duty.kr(Dseq([0.125, 0.125, 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * tR * 0.5, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.5, 0.8) * tR, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq);
					sig = sig * 0.28 * env;
					sig = LPF.ar(sig, 2000);
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.4, 0.2), 0.7));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.08);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.25 * tR, 0.125 * tR), 0.05);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.125 * tR, 0.125 * tR), 0.05 * 0.5);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025 * 0.5);
					sig = sig * 0.8;
					sig = FreeVerb.ar(sig, 0.4, 0.5, 0.5);
					sig = Limiter.ar(sig * 0.45, 0.8);
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/a', sig);
					sig;

				});
			};

			if(b == 0){
				Ndef(\b, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([0.25], inf) * tR, 0, Dseq([Drand([scale[0], Drand(scale, 1)], 1), Drand([scale[1], Drand(scale, 1)], 1), Drand([scale[3], Drand(scale, 1)], 1), Drand(scale, 5), Drand([scale[5], Drand(scale, 1)], 1), scale[2], scale[0], scale[5], scale[6], scale[0], scale[4], Drand(scale, 2)], inf)) * 0.5;
					env = Duty.kr(Dseq([1, 1, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * 0.5 * tR, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.4, 1.3) * tR, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq * (0.98 + (env * 0.02)));
					sig = LFTri.ar(freq + (sig * 200 * env)).blend(sig, 0.25);
					sig = Saw.ar(freq * 0.5, 0.3).blend(sig, 0.7);
					sig = sig * env;
					sig = RLPF.ar(sig, 500 + (env * 3000), 0.9);
					sig = sig * 0.3125;
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.8, 0.2), 0.3));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.08);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.25 * tR, 0.125 * tR), 0.05);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.125 * tR, 0.125 * tR), 0.05 * 0.5);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025 * 0.5);
					sig = sig * 1.35;
					sig = Limiter.ar(sig * 0.45, 0.9) * 1.3;
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/b', sig);
					sig;

				});
			};

			b = 1;

			if(b == 1){
				Ndef(\b, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([0.25, 0.25, 0.125, 0.125, 0.125, 0.125, 0.25, 0.5, 0.25, 0.125, 0.125], inf) * tR, 0, Dseq([Drand([scale[0], Drand(scale, 1)], 1), Drand([scale[1], Drand(scale, 1)], 1), Drand([scale[3], Drand(scale, 1)], 1), Drand(scale, 5), Drand([scale[4], Drand(scale, 1)], 1), Drand([scale[2], Drand(scale, 1)], 1), Drand([scale[0], Drand(scale, 1)], 1), Drand([scale[5], Drand(scale, 1)], 1), Drand([scale[6], Drand(scale, 1)], 1), Drand([scale[0], Drand(scale, 1)], 1),Drand([scale[4], Drand(scale, 1)], 1), Drand(scale, 2)], inf)) * 0.5;
					env = Duty.kr(Dseq([1, 1, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * 0.5 * tR, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.4, 1.3) * tR, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq * (0.98 + (env * 0.02)));
					sig = LFTri.ar(freq + (sig * 200 * env)).blend(sig, 0.25);
					sig = Saw.ar(freq * 0.5, 0.3).blend(sig, 0.7);
					sig = sig * env;
					sig = RLPF.ar(sig, 1500 + (env * 2300), 0.9);
					sig = sig * 0.3125;
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.9, 0.2), 0.3));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.08);

					sig = Limiter.ar(sig * 0.45, 0.9) * 1.3;
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/b', sig);
					sig;

				});
			};

			if(b == 2){
				Ndef(\b, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([0.25, 0.25, 0.125, 0.125, 0.125, 0.125, 0.25, 0.5, 0.25, 0.125, 0.125], inf) * tR * 2, 0, Dseq([Drand([scale[0], Drand(scale, 1)], 1), Drand([scale[1], Drand(scale, 1)], 1), Drand([scale[3], Drand(scale, 1)], 1), Drand(scale, 5), scale[4], scale[2], Drand([scale[0], Drand(scale, 1)], 1), Drand([scale[5], Drand(scale, 1)], 1), Drand([scale[6], Drand(scale, 1)], 1), scale[0], Drand([scale[4], Drand(scale, 1)], 1), Drand(scale, 2)], inf)) * 0.5;
					env = Duty.kr(Dseq([1, 1, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * 0.5 * tR, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.2, 0.9) * tR, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq * [1, 2, 1, 2, 3, 4, 1, 2, 1, 1]).sum * 0.18;
					sig = sig * env;
					sig = sig * 0.3125;
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.9, 0.2), 0.3));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.08);

					sig = sig * 1.35;
					sig = Limiter.ar(sig * 0.45, 0.9) * 1.3;
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/b', sig);
					sig;

				});
			};

			if(b == 3){
				Ndef(\b, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([0.25, 0.25, 0.125, 0.125, 0.125, 0.125, 0.25, 0.5, 0.25, 0.125, 0.125], inf) * tR * 0.5, 0, Dseq([Drand([scale[3], Drand(scale, 1)], 1), Drand([scale[1], Drand(scale, 1)], 1), Drand([scale[1], Drand(scale, 1)], 1), Drand(scale, 5), scale[0], scale[0], scale[0], scale[0], scale[2], Drand(scale, 5), scale[1]], inf)) * 0.5;
					env = Duty.kr(Dseq([0.25, 0.25, 0.25, 0.25, 0.125, 0.125, 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * 0.5 * tR, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.1, 0.5) + LFNoise2.kr(0.3, 0.2).abs * tR, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq * [1, 2, 1, 2, 3, 4, 1, 2, 1, 1]).sum * 0.18;
					sig = Saw.ar(freq).blend(sig, 0.5);
					sig = sig * env;
					sig = sig * 0.2125;
					sig = RLPF.ar(sig, 200 + LFNoise2.kr(0.8, 4500).abs, 0.25 + LFNoise2.kr(0.4, 0.3).abs);
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.9, 0.2), 0.3));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);

					sig = sig * 1.35;
					sig = Limiter.ar(sig * 0.45, 0.9) * 1.3;
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/b', sig);
					sig;

				});
			};

			if(b == 4){
				Ndef(\b, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([0.25, 0.25, 0.125, 0.125, 0.125, 0.125, 0.25, 0.5, 0.25, 0.125, 0.125], inf) * tR * 0.5, 0, Dseq([scale[3], scale[1], scale[1], Drand(scale, 5), scale[0], scale[0], scale[0], scale[0], scale[2], Drand(scale, 5), scale[1]], inf) * Drand([1, 1, 1, 0.5], inf)) * 0.5;
					env = Duty.kr(Dseq([0.25, 0.25, 0.25, 0.25, 0.125, 0.125, 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * 0.5 * tR, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.1, 0.5) + LFNoise2.kr(0.3, 0.2).abs * tR, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq * [1, 2, 1, 2, 3, 4, 1, 2, 1, 1]).sum * 0.18;
					sig = Saw.ar(freq).blend(sig, 0.5);
					sig = sig * 0.2125;
					sig = RLPF.ar(sig, 200 + LFNoise2.kr(0.8, 4500).abs, 0.25 + LFNoise2.kr(0.4, 0.3).abs);
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.9, 0.2), 0.3));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);

					sig = sig * 1.35;
					sig = Limiter.ar(sig * 0.45, 0.9) * 1.3;
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/b', sig);
					sig;

				});
			};

			if(c == 0){
				Ndef(\c, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([Drand([0.25, Dseq([0.125, 0.125], 1)], 1), 0.25, Drand([0.25, Dseq([0.125], 2)], 1), 0.125, 0.125, 0.5, 0.25, 0.125, 0.125], inf) * tR, 0, Dseq([Drand(scale, 3), Drand([scale[4], Drand(scale, 1)], 1), Drand([scale[2], Drand(scale, 1)], 1), Drand([scale[0], Drand(scale, 1)], 1), Drand([scale[5], Drand(scale, 1)], 1), Drand([scale[6], Drand(scale, 1)], 1), Drand([scale[0], Drand(scale, 1)], 1), Drand([scale[4], Drand(scale, 1)], 1), Drand(scale, Drand([2, 3, 4], 1))], inf)) * 2;
					env = Duty.kr(Dseq([Drand([0.25, Dseq([0.125, 0.125], 1)], 1), 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * 0.5 * tR, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.3, 0.9) * tR, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq * (0.98 + (env * 0.02)));
					sig = LFTri.ar(freq + (sig * 200 * env) * (0.99 + (env * 0.01))).blend(sig, 0.5);
					sig = sig * env;
					sig = LPF.ar(sig, 1000 + (env * 2000));
					sig = sig * 0.4;
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.4, 0.2), 0.7));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.08);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.25 * tR, 0.125 * tR), 0.05);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.125 * tR, 0.125 * tR), 0.05 * 0.5);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025 * 0.5);
					sig = sig * 0.8;
					sig = Limiter.ar(sig * 0.45, 0.8);
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/c', sig);
					sig;

				});
			};

			if(c == 1){
				Ndef(\c, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([Drand([0.25, Dseq([0.125, 0.125], 1)], 1), 0.25, Drand([0.25, Dseq([0.125], 2)], 1), 0.125, 0.125, 0.25, 0.25, 0.125, 0.125, 0.125, 0.125], inf) * tR * 0.5, 0, Dseq([Drand(scale, 3), Drand([scale[2], Drand(scale, 1)], 1), Drand([scale[1], Drand(scale, 1)], 1), Drand([scale[0], Drand(scale, 1)], 1), Drand([scale[3], Drand(scale, 1)], 1), Drand([scale[4], Drand(scale, 1)], 1), Drand([scale[0], Drand(scale, 1)], 1), Drand([scale[5], Drand(scale, 1)], 1), Drand(scale, Drand([2, 3, 5], 1))], inf)) * 4;
					env = Duty.kr(Dseq([0.125, 0.125, 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * 0.25 * tR, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.3, 0.9) * tR * 0.5, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq * (0.98 + (env * 0.02)));
					sig = LFTri.ar(freq + (sig * 200 * env) * (0.99 + (env * 0.01))).blend(sig, 0.5);
					sig = sig * env;
					sig = Pulse.ar(freq * 0.5, 0.5).blend(sig, 0.6);
					sig = LPF.ar(sig, 1300 + (env * 1000));
					sig = sig * 0.4;
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.95, 0.2), 0.7));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.08);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.25 * tR, 0.125 * tR), 0.05);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.125 * tR, 0.125 * tR), 0.05 * 0.5);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025 * 0.5);
					sig = sig * 0.8;
					sig = FreeVerb.ar(sig, 0.5, 0.5, 0.5);
					sig = Limiter.ar(sig * 0.45, 0.8);
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/c', sig);
					sig;

				});
			};


			if(c == 2){
				Ndef(\c, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([Drand([0.25, Dseq([0.125, 0.125], 1)], 1), Drand([0.25, Dseq([0.125, 0.125], 1)], 1), Drand([0.25, Dseq([0.125], 2)], 1), 0.125, 0.125, 0.25, 0.25, 0.125, 0.125, 0.125, 0.125], inf) * tR, 0, Dseq([Drand(scale, Drand([8, 5, 1], 1)), Drand([scale[4], Drand(scale, 1)], 1), scale[0], Drand([scale[2], Drand(scale, 1)], 1), Drand([scale[3], Drand(scale, 1)], 1), scale[2], scale[1], Drand([scale[2], Drand(scale, 1)], 1), Drand(scale, Drand([2, 1, 5], 1))], inf) * Drand([2, 1, 0.5], inf)) * 2;
					env = Duty.kr(Dseq([0.125, 0.125, 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * 0.25 * tR, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(1.3, 2.5) * tR, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq * (0.98 + (env * 0.02)));
					sig = LFTri.ar(freq + (sig * 200 * env) * (0.99 + (env * 0.01))).blend(sig, 0.5);
					sig = sig * env;
					sig = Pulse.ar(freq * 0.5, 0.5).blend(sig, 0.6);
					sig = Saw.ar(freq).blend(sig, 0.5);
					sig = LPF.ar(sig, 2300 + (env * 1000));
					sig = sig * 0.27;
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.4, 0.2), 0.7));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.08);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.25 * tR, 0.125 * tR), 0.05);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.125 * tR, 0.125 * tR), 0.05 * 0.5);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025 * 0.5);
					sig = sig * 0.8;
					sig = FreeVerb.ar(sig, 0.6, 0.5, 0.5);
					sig = Limiter.ar(sig * 0.45, 0.8);
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/c', sig);
					sig;

				});
			};

			if(c == 3){
				Ndef(\c, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([0.125, 0.125, 0.25, Drand([0.25, Dseq([0.125], 2)], 1), 0.125, 0.125, 0.25, 0.25, 0.5], inf) * tR, 0, Dseq([Drand(scale, Drand([8, 5, 1], 1)), Drand([scale[5], Drand(scale, 1)], 1), Drand([scale[4], Drand(scale, 1)], 1), Drand([scale[1], Drand(scale, 1)], 1), Drand([scale[3], Drand(scale, 1)], 1), Drand([scale[0], Drand(scale, 1)], 1), Drand([scale[1], Drand(scale, 1)], 1), Drand([scale[3], Drand(scale, 1)], 1), Drand(scale, Drand([2, 1, 5], 1))], inf) * Drand([2, 1, 0.5, 0.25, 1, 0.5], inf)) * 4;
					env = Duty.kr(Dseq([0.125, 0.125, 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * tR * 0.5, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.3, 0.5) * tR, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq);
					sig = sig * 0.2 * env;
					sig = LPF.ar(sig, 2000);
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.4, 0.2), 0.7));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.08);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.125 * tR, 0.125 * tR), 0.05 * 0.5);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025 * 0.5);
					sig = sig * 0.8;
					sig = FreeVerb.ar(sig, 0.4, 0.5, 0.5);
					sig = Limiter.ar(sig * 0.45, 0.8);
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/c', sig);
					sig;

				});
			};


			if(c == 4){
				Ndef(\c, {
					var env, sig, freq, tr;
					freq = Duty.kr(Dseq([0.5, Drand([0.25, Dseq([0.125], 2)], 1), 0.125, 0.125, 0.25, 0.25, 0.5], inf) * tR, 0, Dseq([Drand(scale, Drand([8, 5, 1], 1)), Drand([scale[5], Drand(scale, 1)], 1), Drand([scale[4], Drand(scale, 1)], 1), Drand([scale[1], Drand(scale, 1)], 1), Drand([scale[6], Drand(scale, 1)], 1), scale[0], Drand([scale[1], Drand(scale, 1)], 1), Drand([scale[3], Drand(scale, 1)], 1), Drand(scale, Drand([2, 1, 5], 1))], inf) * Drand([2, 1, 0.5, 0.25, 1, 0.5], inf)) * 2;
					env = Duty.kr(Dseq([0.125, 0.125, 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5], inf) * tR * 0.5, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.5, 0.8) * tR, 1, [-4, 1]), env);
					sig = SinOsc.ar(freq);
					sig = sig * 0.28 * env;
					sig = LPF.ar(sig, 2000);
					sig = Pan2.ar(sig, LFNoise2.kr(1 + LFNoise2.kr(0.4, 0.2), 0.7));
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.2);
					sig = sig.blend(DelayN.ar(LPF.ar(sig, 1500), 0.25 * tR, 0.25 * tR), 0.1);
					sig = sig.blend(DelayN.ar(HPF.ar(sig, 500), 0.25 * tR, 0.25 * tR), 0.08);
					sig = sig.blend(DelayN.ar(LPF.ar(HPF.ar(sig, 300), 3000), 0.25 * tR, 0.125 * tR), 0.05);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025);
					sig = sig.blend(DelayN.ar(BPF.ar(sig, 500), 0.25 * tR, 0.125 * tR), 0.025 * 0.5);
					sig = sig * 0.8;
					sig = FreeVerb.ar(sig, 0.4, 0.5, 0.5);
					sig = Limiter.ar(sig * 0.45, 0.8);
					tr = Impulse.ar(3);
					SendReply.ar(tr, '/c', sig);
					sig;

				});
			};

			OSCdef(\a, {
				arg sig;
				~aC = (sig[3].abs * 20).clip2(1);
			}, '/a');

			OSCdef(\b, {
				arg sig;
				~bC = (sig[3].abs * 20).clip2(1);
			}, '/b');

			OSCdef(\c, {
				arg sig;
				~cC = (sig[3].abs * 20).clip2(1);
			}, '/c');




			if(d == 0){

				Ndef(\d, {
					var env, sig, freq;
					env = Duty.kr(2 * tR, 0, Dseq([1, 0], inf));
					freq = Duty.kr(4 * tR, 0, Dseq([[scale[3], scale[5]], [scale[2], scale[4]], [scale[1], scale[6]], [scale[0], scale[4]]], inf)) * 2;
					env = EnvGen.kr(Env([0, 1, 0], [rrand(1.8, 2.5), rrand(1.5, 3.5)] * tR), env);
					sig = SinOsc.ar(freq, 0, 0.3).sum;
					sig = SinOsc.ar(freq + (sig * 140), 0, 0.2).sum;
					sig = sig * env * 0.8;
					sig = Pan2.ar(sig, -0.2);
					sig = FreeVerb.ar(sig, 0.5, 0.6, 0.6);
				});

			};


			if(d == 1){
				Ndef(\d, {
					var env, sig, freq;
					env = Duty.kr(2 * tR, 0, Dseq([1, 0], inf));
					freq = Duty.kr(4 * tR, 0, Dseq([[scale[4], scale[6]], [scale[3], scale[1] * 2], [scale[3], scale[0] * 2], [scale[0], scale[5]]], inf)) * 2;
					env = EnvGen.kr(Env([0, 1, 0], [1.8, 2.8]), env);
					sig = SinOsc.ar(freq, 0, 0.3).sum;
					sig = SinOsc.ar(freq + (sig * 120), 0, 0.2).sum;
					sig = Pulse.ar(freq, 0.3, 0.2).sum.blend(sig, 0.2);
					sig = LPF.ar(sig, 1700);
					sig = HPF.ar(sig, 800);
					sig = sig * env * 0.8;
					sig = Pan2.ar(sig, 0.2);
					sig = FreeVerb.ar(sig, 0.5, 0.6, 0.6);
				});
			};

			if(d == 2){
				Ndef(\d, {
					var env, sig, freq;
					env = Duty.kr(2 * tR, 0, Dseq([1, 0], inf));
					freq = Duty.kr(4 * tR, 0, Dseq([[scale[0], scale[4]], [scale[1], scale[3]], [scale[1], scale[4]], [scale[6], scale[2]]], inf)) * 4;
					env = EnvGen.kr(Env([0, 1, 0], [1.8, 2.8]), env);
					sig = SinOsc.ar(freq, 0, 0.3).sum;
					sig = SinOsc.ar(freq + (sig * 120), 0, 0.2).sum;
					sig = Pulse.ar(freq, 0.3, 0.2).sum.blend(sig, 0.2);
					sig = LPF.ar(sig, 1400);
					sig = HPF.ar(sig, 800);
					sig = sig * env * 0.75;
					sig = Pan2.ar(sig, -0.25);
					sig = FreeVerb.ar(sig, 0.5, 0.6, 0.6);
				});
			};

			if(d == 3){
				Ndef(\d, {
					var env, sig, freq;
					env = Duty.kr(2 * tR, 0, Dseq([1, 0], inf));
					freq = Duty.kr(4 * tR, 0, Dseq([[scale[2], scale[4]], [scale[1], scale[3]], [scale[0], scale[3]], [scale[4], scale[1]]], inf)) * 4;
					env = EnvGen.kr(Env([0, 1, 0], [1.8, 2.8]), env);
					sig = SinOsc.ar(freq, 0, 0.3).sum;
					sig = SinOsc.ar(freq + (sig * 120), 0, 0.2).sum;
					sig = Pulse.ar(freq, 0.3, 0.2).sum.blend(sig, 0.5 * env);
					sig = LPF.ar(sig, 400 + (env * 2000));
					sig = HPF.ar(sig, 800);
					sig = sig * env * 0.75;
					sig = Pan2.ar(sig, -0.25);
					sig = FreeVerb.ar(sig, 0.5, 0.6, 0.6);
				});
			};

			if(d == 4){
				Ndef(\d, {
					var env, sig, freq;
					env = Duty.kr(2 * tR, 0, Dseq([1, 0], inf));
					freq = Duty.kr(4 * tR, 0, Dseq([[scale[4], scale[4] * 0.5], [scale[2], scale[3] * 0.5], [scale[0], scale[4]], [scale[2] * 0.5, scale[1]]], inf)) * 4;
					env = EnvGen.kr(Env([0, 1, 0], [1.8, 2.8]), env);
					sig = SinOsc.ar(freq, 0, 0.3).sum;
					sig = SinOsc.ar(freq + (sig * 220), 0, 0.2).sum;
					sig = Pulse.ar(freq, 0.3, 0.2).sum.blend(sig, 0.9 * env);
					sig = LPF.ar(sig, 400 + (env * 2000));
					sig = HPF.ar(sig, 800);
					sig = sig * env * 0.75;
					sig = Pan2.ar(sig, 0.125);
					sig = FreeVerb.ar(sig * 0.97, 0.6, 0.6, 0.6);
				});
			};



			if(e == 0){

				Ndef(\e, {
					var env, sig;
					env = Duty.kr(0.125 * tMul * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([1, 0, 1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, 0.09, 1, rrand(-5.0, 0.2)), env);
					sig = SinOsc.ar(10 + (env * 230) + (LPF.ar(RLPF.ar(WhiteNoise.ar(180), 400).softclip * 50, 500)), 0, 1) * env;
					sig = (sig * 1.25).softclip * 1.05;
					sig = LPF.ar(sig, 400 + (env * 1000));
					sig = Pan2.ar(sig, 0) * 0.5 * 0.9;
				});

			};


			if(e == 1){

				Ndef(\e, {
					var env, sig;
					env = Duty.kr(0.125 * tMul * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([1, 0, 1, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, 0.18, 1, rrand(-9.0, 0.2)), env);
					sig = SinOsc.ar(5 + (env * 200) + (LPF.ar(RLPF.ar(WhiteNoise.ar(180), 200).softclip * 50, 300)), 0, 1);
					sig = sig * env;
					sig = (sig * 2.45).softclip;

					sig = LPF.ar(sig, 950 + (env * 2000));
					sig = HPF.ar(sig, 50);
					sig = sig * 1.18;
					sig = LPF.ar(sig, 4500);
					sig = Pan2.ar(sig, 0) * 0.32;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 100), 500), 1.0, 0.9, 0.2).blend(sig, 0.8) * 0.9;
				});

			};



			if(e == 2){

				Ndef(\e, {
					var env, sig;
					env = Duty.kr(0.125 * tMul * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([1, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, 0.225, 1, rrand(-7.0, -0.2) - 2.0), env);
					sig = SinOsc.ar(40 + (env * 220) + (LPF.ar(RLPF.ar(WhiteNoise.ar(180), 200).softclip * 50, 300)), 0, 1) * env;
					sig = (sig * 1.1).softclip;
					sig = LPF.ar(sig, 400 + (env * 2000));
					sig = LPF.ar(sig, 4500);
					sig = Pan2.ar(sig, 0) * 0.58;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 400 - (env * 150)), 1000 + (env * 2000)), 1.0, 0.9, 0.5).blend(sig, 0.75) * 0.9;
				});

			};


			if(e == 3){

				Ndef(\e, {
					var env, sig;
					env = Duty.kr(0.125 * tMul * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([1, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0], inf));
					env = EnvGen.kr(Env.perc(0.001, 0.175, 1, [-4.5, -0.5]), env);
					sig = SinOsc.ar(5 + (env * 150) + (LPF.ar(RLPF.ar(WhiteNoise.ar(20 * env), 20 * env).softclip * 20 * env, 300 * env)), 0, 1) * env;
					sig = (sig * 2.5).softclip * env;
					sig = LPF.ar(sig, 800 + (env * 200));
					sig = LPF.ar(sig, 4500);
					sig = Pan2.ar(sig, 0) * 0.5;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 400 - (env * 150)), 1000 + (env * 2000)), 1.0, 0.9, 0.5).blend(sig, 0.92) * 0.9;
				});

			};


			if(e == 4){

				Ndef(\e, {
					var env, sig;
					env = Duty.kr(0.125 * tMul * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([1, 0, 0, 0, 0, 0, 0, 0], inf));
					env = EnvGen.kr(Env.perc(0.001, 0.18, 1, [-4.5, -0.5]), env);
					sig = SinOsc.ar(0.4 + (env * 150) + (LPF.ar(RLPF.ar(WhiteNoise.ar(20 * env), 20 * env).softclip * 20 * env, 300 * env)), 0, 1) * env;
					sig = (sig * 2.5).softclip * env;
					sig = LPF.ar(sig, 200 + (env * 200));
					sig = LPF.ar(sig, 4500);
					sig = (sig * 50).floor;
					sig = LPF.ar(sig, 1000);
					sig = sig * 0.034;
					sig = sig.softclip;
					sig = Pan2.ar(sig, 0) * 0.5;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 400 - (env * 150)), 1000 + (env * 2000)), 1.0, 0.9, 0.5).blend(sig, 0.98) * 0.9;
				});

			};



			if(f == 0){

				Ndef(\f, {
					var env, sig;
					env = Duty.kr(0.125 * tMul * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([0, Drand([1, 0], 1), 0, 0, 1, 0, Drand([1, 0], 1), 0], inf));
					env = EnvGen.kr(Env.perc(0.001, 0.175, 1, [-4.5, -0.5]), env);
					sig = SinOsc.ar(200 + (env * 150) + (LPF.ar(RLPF.ar(WhiteNoise.ar(20 * env), 2000 * env).softclip * 20 * env, 300 * env)), 0, 1) * env;
					sig = (sig * 2.5).softclip * env;
					sig = LPF.ar(sig, 4500);
					sig = sig.blend(WhiteNoise.ar * env, 0.05);
					sig = sig.softclip;
					sig = Pan2.ar(sig,  LFNoise2.kr(0.825, 0.35)) * 0.5;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 400 - (env * 150)), 1000 + (env * 2000)), 1.0, 0.9, 0.5).blend(sig, 0.9) * 0.9;
				});

			};

			if(f == 1){

				Ndef(\f, {
					var env, sig;
					env = Duty.kr(0.125 *  tMul * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([0, 1, 0, 1, 0, 0, 1, 0, 0, 1, 0, 0, 0, 0, 0, 0], inf));
					env = EnvGen.kr(Env.perc(0.001, 0.075, 1, [-4.5, -0.5]), env);
					sig = SinOsc.ar(180 + (env * 130) + (LPF.ar(RLPF.ar(WhiteNoise.ar(20 * env), 2000 * env).softclip * 20 * env, 300 * env)), 0, 1) * env;
					sig = (sig * 2.5).softclip * env;
					sig = LPF.ar(sig, 4500);
					sig = sig.blend(WhiteNoise.ar * env, 0.025);
					sig = sig.softclip;
					sig = Pan2.ar(sig,  LFNoise2.kr(1.0)) * 0.5;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 400 - (env * 150)), 2000 + (env * 2000)), 1.0, 0.6, 0.5).blend(sig, 0.9) * 0.9;
				});

			};


			if(f == 2){

				Ndef(\f, {
					var env, sig, in;
					env = Duty.kr(0.125 * tMul * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([0, Drand([1, 0], 1), 0, 0, Drand([1, 0], 1), 0, 0, 0, 0, 1, 0, 1, 0, 0, 1, 0], inf));
					env = EnvGen.kr(Env.perc(0.001, 0.05, 1, [-7.5, -0.5]), env);
					in = LocalIn.ar * 1700;
					sig = SinOsc.ar(200 + (env * 150) + (in * env), 0, 1) * env;
					sig = (sig * 2.5).softclip * env;
					sig = LPF.ar(sig, 4500);
					LocalOut.ar(sig);
					sig = sig.blend(WhiteNoise.ar * env, 0.075);
					sig = sig.softclip;
					sig = Pan2.ar(sig, LFNoise2.kr(0.5, 0.5)) * 0.3;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 600 - (env * 150)), 4000 + (env * 2000)), 1.0, 0.6, 0.5).blend(sig, 0.7) * 0.9;
				});

			};

			if(f == 3){

				Ndef(\f, {
					var env, sig, in;
					env = Duty.kr(0.125 * tMul * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([0, 0, 0, 0, 1, 0, 0, 0], inf));
					env = EnvGen.kr(Env.perc(0.001, 0.35, 1, [-7.5, -0.5]), env);
					in = LocalIn.ar * 2700;
					sig = SinOsc.ar(200 + (env * 150) + (in * env), 0, 1) * env;
					sig = (sig * 2.5).softclip * env;
					sig = LPF.ar(sig, 2000 + (env * 200));
					sig = (sig * 50).floor.blend(sig, 0.5);
					sig = sig * env * 0.15;
					sig = (sig * 0.3).softclip;
					sig = LPF.ar(sig, 4500);
					LocalOut.ar(sig);
					sig = sig.blend(WhiteNoise.ar * env, 0.015);
					sig = sig.softclip;
					sig = Pan2.ar(sig,  0) * 0.3;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 600 - (env * 150)), 4000 + (env * 2000)), 1.0, 0.6, 0.5).blend(sig, 0.7) * 0.9;
				});

			};


			if(f == 4){

				Ndef(\f, {
					var env, sig, in;
					env = Duty.kr(0.125 * tMul * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([0, 1, 0, 0, 0, 0, 1, 0], inf));
					env = EnvGen.kr(Env.perc(0.001, 0.25, 1, [-7.5, -2.5]), env);
					in = LocalIn.ar * 2700;
					sig = SinOsc.ar(200 + (env * 150) + (in * env * 0.3), 0, 1) * env;
					sig = sig.blend(SinOsc.ar(100 + (env * 75), 0, 1) * env, 0.5);
					sig = (sig * 2.5).softclip * env;
					sig = LPF.ar(sig, 2000 + (env * 200));
					sig = sig * env * 0.15;
					sig = (sig * 25.3).softclip;
					sig = sig * 0.2;
					sig = LPF.ar(sig, 4500);
					LocalOut.ar(sig);
					sig = sig.blend(WhiteNoise.ar * env, 0.15);
					sig = sig.softclip;
					sig = Pan2.ar(sig,  LFNoise2.kr(1.25, 0.25)) * 0.3;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 600 - (env * 150)), 4000 + (env * 2000)), 1.0, 0.6, 0.5).blend(sig, 0.6) * 0.9;
				});

			};


			if(g == 0){
				Ndef(\g, {
					var env, sig;
					env = Duty.kr(0.125 * [0.5, 1.0].choose * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.06, 0.6) + LFNoise2.kr(SinOsc.ar(0.4), 0.1).abs), env);
					sig = Pulse.ar([root.midicps * 2, root.midicps * 2 + 0.7], 0.45, 0.1).sum * env;
					sig = LPF.ar(sig, 7000);
					sig = HPF.ar(sig, 1200);
					sig = WhiteNoise.ar(0.1 * env).blend(sig, 0.8)  * 0.7;
					sig = Pan2.ar(sig, LFNoise2.kr(0.9, 0.3));
					sig = FreeVerb.ar(DelayN.ar(HPF.ar(LPF.ar(sig, 6000), 1000), 0.01, 0.01), 0.5, 0.1, 0.2).blend(sig, 0.7) * 0.8;
				});

			};

			if(g == 1){
				Ndef(\g, {
					var env, sig;
					env = Duty.kr(0.125 * [0.5, 1.0].choose * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.06, 0.6) + LFNoise2.kr(SinOsc.ar(0.4), 0.4).abs), env);
					sig = Pulse.ar([root.midicps * 2, root.midicps * 2 + 0.7], 0.45, 0.1).sum * env;
					sig = LPF.ar(sig, 7000);
					sig = HPF.ar(sig, 1200);
					sig = WhiteNoise.ar(0.1 * env).blend(sig, 0.8)  * 0.7;
					sig = HPF.ar(sig, 500);
					sig = Pan2.ar(sig, LFNoise2.kr(0.5, 0.6));
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.25 * tR), 0.2);
					sig = FreeVerb.ar(DelayN.ar(HPF.ar(LPF.ar(sig, 6000), 1000), 0.01, 0.01), 0.5, 0.1, 0.2).blend(sig, 0.7) * 0.8;
				});

			};

			if(g == 2){
				Ndef(\g, {
					var env, sig;
					env = Duty.kr(0.125 * [0.5, 1.0].choose * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Drand([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.06, 0.09) + LFNoise2.kr(SinOsc.ar(0.4), 0.4).abs), env);
					sig = SinOsc.ar(root.midicps * 4 * [1, 2, 3, 1.3, 4.3, 3.04, 8.3, 10.2, 11.1, 11.09, 12.5, 12.45, 8.22, 10, 10.1, 11, 11.2, 11.12, 11.4, 9.86, 9.91], 0, 0.03).sum * env;
					sig = HPF.ar(sig, 2200);
					sig = WhiteNoise.ar(0.1 * env).blend(sig, 0.4)  * 0.6;
					sig = HPF.ar(sig, 500);
					sig = Pan2.ar(sig, LFNoise2.kr(0.5, 0.6));
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.25 * tR), 0.1);
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.25 * tR), 0.08);
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.25 * tR), 0.1);
					sig = FreeVerb.ar(DelayN.ar(HPF.ar(LPF.ar(sig, 6000), 1000), 0.01, 0.01), 0.5, 0.1, 0.2).blend(sig, 0.7) * 0.8;
				});

			};

			if(g == 3){
				Ndef(\g, {
					var env, sig;
					env = Duty.kr(0.125 * [0.5, 1.0].choose * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.06, 0.09) + LFNoise2.kr(SinOsc.ar(0.4), 0.4).abs), env);
					sig = SinOsc.ar(root.midicps * 4 * [1, 2, 3, 1.3, 4.3, 3.04, 8.3, 10.2, 11.1, 11.09, 12.5, 12.45, 8.22, 10, 10.1, 11, 11.2, 11.12, 11.4, 9.86, 9.91], 0, 0.03).sum * env;
					sig = HPF.ar(sig, 2200);
					sig = WhiteNoise.ar(0.1 * env).blend(sig, 0.4);
					sig = HPF.ar(sig, 500);
					sig = Pan2.ar(sig, LFNoise2.kr(0.5, 0.6))  * 0.6;
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.125 * tR), 0.14);
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.125 * tR), 0.09);
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.125 * tR), 0.08);
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.125 * tR), 0.1);
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.125 * tR), 0.1);
					sig = FreeVerb.ar(DelayN.ar(HPF.ar(LPF.ar(sig, 6000), 1000), 0.01, 0.01), 0.5, 0.1, 0.2).blend(sig, 0.7) * 0.8;
				});

			};

			if(g == 4){
				Ndef(\g, {
					var env, sig;
					env = Duty.kr(0.125 * [0.5, 1.0].choose * tR, 0, Dseq([1, 0], inf));
					env = Demand.kr(env, 0, Dseq([1, 0], inf));
					env = EnvGen.kr(Env.perc(0.01, rrand(0.06, 0.09) + LFNoise2.kr(SinOsc.ar(0.4), 0.4).abs), env);
					sig = SinOsc.ar(root.midicps * 4 * [1, 2, 3, 1.3, 4.3, 3.04, 8.3, 10.2, 11.1, 11.09, 12.5, 12.45, 8.22, 10, 10.1, 11, 11.2, 11.12, 11.4, 9.86, 9.91], 0, 0.03).sum * env;
					sig = HPF.ar(sig, 1200);
					sig = WhiteNoise.ar(0.1 * env).blend(sig, 0.7) * 0.6;
					sig = HPF.ar(sig, 500);
					sig = Pan2.ar(sig, LFNoise2.kr(1.5, 1.0));
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.125 * tR), 0.14);
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.125 * tR), 0.09);
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.125 * tR), 0.08);
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.125 * tR), 0.1);
					sig = sig.blend(DelayN.ar(sig, 0.25 * tR, 0.125 * tR), 0.1);
					sig = FreeVerb.ar(DelayN.ar(HPF.ar(LPF.ar(sig, 6000), 1000), 0.01, 0.01), 0.5, 0.1, 0.2).blend(sig, 0.7) * 0.8;
				});

			};

			Ndef(\visual, {
				var sig;
				sig = [Ndef(\a).ar, Ndef(\b).ar, Ndef(\c).ar, Ndef(\d).ar, Ndef(\e).ar, Ndef(\f).ar, Ndef(\g).ar] * 0.5;
				sig = sig.sum;
				sig = [sig, DelayN.ar(sig, 0.025, 0.025)];
				Out.ar(~visual, sig);

			});

			Ndef(\visual).play;



			if(changeBool <= 0){
				Ndef(\a).fadeTime_(0.8);
				Ndef(\b).fadeTime_(0.8);
				Ndef(\c).fadeTime_(0.8);
				Ndef(\d).fadeTime_(0.8);
				Ndef(\e).fadeTime_(0.03);
				Ndef(\f).fadeTime_(0.03);
				Ndef(\g).fadeTime_(0.03);
			}{
				Ndef(\a).fadeTime_(0.1);
				Ndef(\b).fadeTime_(0.1);
				Ndef(\c).fadeTime_(0.1);
				Ndef(\d).fadeTime_(0.1);
				Ndef(\e).fadeTime_(0.1);
				Ndef(\f).fadeTime_(0.1);
				Ndef(\g).fadeTime_(0.1);
			};



			Ndef(\a).play;
			Ndef(\b).play;
			Ndef(\c).play;
			Ndef(\d).play;
			Ndef(\e).play;
			Ndef(\f).play;
			Ndef(\g).play;
			if(bassBool <= 0){
				Ndef(\b).free;
			};

			if(cBool <= 0){
				Ndef(\c).free;
			};

			if(padBool <= 0){
				Ndef(\d).free;
			};

			if(kickBool <= 0){
				Ndef(\e).free;
			};

			if(snareBool <= 0){
				Ndef(\f).free;
			};

			if(hatBool <= 0){
				Ndef(\g).free;
			};

			if(drumBool <= 0){
				Ndef(\e).free;
				Ndef(\f).free;
				Ndef(\g).free;
			};



		};


		Task({
			scope = Server.local.scope;
			scope.bus_(~visual);

			loop{

				scope.scopeView.waveColors_([Color(~aC, ~bC, ~cC)]);

				wait(0.4);
			};
		}).play(AppClock);

		Task({
			loop{

				//~track = track;
				track.();
				wait(
					[8, 32, 16, 32, 16, 32, 64, 128, 256, 256, 128, 128, 128, 64, 32, 128, 64].choose * tR);

			};
		}).play;


		//~track.();






	}
}













Livestream42 : Livestream {

	*play {
		var tuning, scale, tSig, clock, time, drumArray, kickArray, snareArray, snareNum, snare2Num, snare2Array, kickNum, index, drumDur, hatArray, genLoop, drumBool, acidBool, lead2Bool, melody, chords, fRatio, tRatio, padBool, kickBool, snareBool, snare2Bool, hatBool, tempBool, scaleBool, pluckBool, scope, percArray, percNum, percBool;


		~visual = Bus.audio(Server.local, 2);
		~reverb = Bus.audio(Server.local, 2);
		~distortion = Bus.audio(Server.local, 2);


		scope = Server.local.scope;
		scope.bus_(~visual);


		~aC = 0.5;
		~bC = 0.5;
		~cC = 0.5;


		genLoop = {


			scaleBool = rrand(-4, 2);
			if((scaleBool >= 1) || ~tuning.isNil){
				~tuning = TuningArray.edo(rrand(45.5, 52.8), 38);
				tuning = ~tuning;
				~scale = [tuning[0], tuning[6], tuning[11], tuning[16], tuning[21], tuning[[22, 25, 25, 28, 28, 28, 28, 23, 25, 28].choose], tuning[33]];
				scale = ~scale;
			};
			tuning = ~tuning;
			scale = ~scale;
			fRatio = scale[4]/scale[0];
			tRatio = scale[2]/scale[0];

			tempBool = rrand(-4, 2);
			if((tempBool >= 1)|| ~tSig.isNil){
				~tSig = rrand(3, 13);
				tSig = ~tSig;
				~time = rrand(60.0, 125.0)/60;
				time = ~time;
				~clock = TempoClock(time);
				clock = ~clock;
			};
			tSig = ~tSig;
			time = ~time;
			clock = TempoClock(time);
			drumArray = Array.fill(tSig * [4, 8, 16].choose, {rrand(0, 3)});
			hatArray = Array.fill(drumArray.size, {rrand(0, 1)});
			kickNum = drumArray[0];
			if(kickNum == 0){
				snareNum = 1;
			}{
				snareNum = 0;
			};

			snare2Num = 2;
			if(kickNum == 2){
				snare2Num = 1;
			};
			percNum = 3;
			if(kickNum == 3){
				percNum = 1;
			};

			drumBool = rrand(-2, 8);
			acidBool = rrand(-2, 3);
			lead2Bool = rrand(-2, 3);
			padBool = rrand(-2, 3);
			kickBool = rrand(-1, 3);
			snareBool = rrand(-1, 3);
			snare2Bool = rrand(-1, 3);
			hatBool = rrand(-1, 3);
			pluckBool = rrand(-2, 3);
			percBool = rrand(-2, 3);


			index = 0;
			kickArray = Array.fill(drumArray.size, {
				var sym;
				if(drumArray[index] == kickNum){
					sym = \kick;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});

			index = 0;
			snareArray = Array.fill(drumArray.size, {
				var sym;
				if(drumArray[index] == snareNum){
					sym = \snare;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});

			index = 0;
			snare2Array = Array.fill(drumArray.size, {
				var sym;
				if(drumArray[index] == snare2Num){
					sym = \snare2;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});

			index = 0;
			hatArray = Array.fill(hatArray.size, {
				var sym;
				if(hatArray[index] == 1){
					sym = \hat;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});

			index = 0;
			percArray = Array.fill(drumArray.size, {
				var sym;
				if(drumArray[index] == percNum){
					sym = \perc;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});




			melody = [tSig * [1, 2, 4].choose, tSig * [1, 2, 4].choose, rrand(3, 28)].choose;
			chords = Array.fill([4, 8].choose, {[scale[rrand(0, 6)], scale[rrand(0, 6)], scale[rrand(0, 6)]]};);






			(Ndef(\reverb, {
				var sig;
				sig = In.ar(~reverb, 2);
				sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 350), 1500), 1.0, 0.6, 0.3).blend(sig, rrand(0.1, 0.6));
				sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 350), 1500), 1.0, 0.6, 0.3).blend(sig, rrand(0.1, 0.6)) * 1.25;
				Out.ar(0, sig);
			}));

			Ndef(\reverb).fadeTime = 3.5;

			(Ndef(\distortion, {
				var sig;
				sig = In.ar(~distortion, 2);
				sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.1, 0.2, 0.1, 0.3);
				sig = MojiDistort2.ar(sig, 0.8, 0.1, 0.1, 0.2, 0.1, 0.3);
				sig = MojiDistort2.ar(sig, 0.3, 0.3, 0.1, 0.2, 0.1, 0.3);
				sig = MojiDistort2.ar(sig, 0.1, 0.01, 0.01, 0.01, 0.01, 0.01) * 0.6;
				Out.ar(0, sig);
			}));

			(SynthDef(\pad, {
				var env, sig, mod;
				env = Env.perc(\atk.kr(2.5), \dec.kr(2.0), \am.kr(1.0), [3.0, 2.0]).kr(2);
				mod = SinOsc.ar(\freq.kr(440) * fRatio * 2, 0, \mmul.kr(1.0));
				sig = SinOsc.ar(\freq.kr + (mod * 80) , (0 + (mod * 0.2 * env)).clip2(0.99), \mul.kr(1.0)) * 0.8;
				sig = Pan2.ar(sig * env, \pan.kr(0.0));
				sig = sig * 0.5;
				Out.ar(\out.kr(0), sig);
			}).add;
			);

			(SynthDef(\kick, {
				var env, sig;
				env = Env.perc(0.01, 0.38, \am.kr(1.0), -5.5).kr(2);
				sig = SinOsc.ar(0.3 + (env * 100), 0, \mul.kr(1.0));sig = sig * 0.5;
				sig = sig * env * 1.1;
				sig = ((sig * 2).floor * 0.5).blend(sig, 0.975 + rrand(0.0, 0.025));
				sig = MojiDistort2.ar(sig, 0.35, 0.2, 3);
				sig = MojiCompressor.ar(sig, 0.5, 0.7, 1.5, 0.05, 0.03, 1.35);
				sig = MojiDistort2.ar(sig, 0.3, 0.01, 0.01, 0.02, 0.1, 0.1);
				sig = Pan2.ar(sig, \pan.kr(0));
				sig = MojiDistort2.ar(sig, 0.4, 0.03, 0.08, 0.1);
				sig = MojiDistort2.ar(sig, 0.3, 0.03, 0.08, 0.15, 0.5, 1);
				sig = ((sig * 3).floor * 0.25).blend(sig, (0.975 + rrand(0.0, 0.025) * 1.4).clip2(1.0));
				sig = sig * env * 0.8;
				sig = MojiDistort2.ar(sig, 0.9, 0.02, 0.02, 0.02, 0.02, 1);
				sig = RLPF.ar(sig, 2000 + (env * 1500), 0.5 + (env * 0.4));
				sig = MojiDistort2.ar(sig, 0.8, 0.29, 0.25, 0.25, 0.8, 2.5) * 3;
				sig = Limiter.ar(sig, 1.0) * 0.725;
				sig = sig * 0.5;
				sig = sig * 0.5;
				Out.ar(\out.kr(0), sig * 0.1);
				Out.ar(0, sig * 0.9);
			}).add;
			);


			(SynthDef(\snare, {
				var env, sig;
				env = Env.perc(0.01, 0.05, \am.kr(1.0), -5).kr;
				sig = SinOsc.ar(scale[0] * 4 + (env * 350) + WhiteNoise.ar(rrand(0.0, 800.0) + (rrand(0.0, 1500.0) * env)), 0, \mul.kr(1.0));
				sig = sig.blend(PinkNoise.ar.blend(WhiteNoise.ar, rrand(0.0, 1.0)), rrand(0.0, 0.065));
				sig = HPF.ar(sig, 300);
				sig = LPF.ar(sig, 7800);
				env = Env.perc(0.01, 0.25, \am.kr(1.0), -7.0).kr(2);
				sig = sig * env * rrand(0.6, 0.8);

				sig = MojiDistort2.ar(sig, rrand(0.1, 0.35), 0.2, 3);
				sig = MojiCompressor.ar(sig, 0.8, 0.65, 3.9, 0.02, 0.04, 1.35);
				sig = MojiDistort2.ar(sig, rrand(0.05, 0.3), 0.01, 0.01, 0.05, 0.1, 0.1);
				sig = sig * 0.17;
				sig = Pan2.ar(sig, \pan.kr(0));
				sig = MojiDistort3.ar(sig, 0.3, 0.03, 0.08, 0.1);
				sig = MojiDistort3.ar(sig, 0.1, 0.03, 0.08, 0.1, 0.5, 1);

				sig = sig * 0.5;
				sig = sig * 0.5;
				Out.ar(\out.kr(0), sig) * 0.5;
				Out.ar(~reverb, sig * 0.15);
			}).add;
			);


			(SynthDef(\snare2, {
				var env, sig, in, fb;
				in = LocalIn.ar;
				env = Env.perc(0.01, 0.05, \am.kr(1.0), -5).kr;
				sig = SinOsc.ar(scale[0] * 5 + (env * 150) + (in * 10000 * env * 2), 0, \mul.kr(1.0));

				env = Env.perc(0.01, 0.4, \am.kr(1.0), -7.0).kr(2);
				fb = DelayN.ar(sig, 0.001, 0.001);
				sig = sig * (1 + (fb * 3.5));
				fb = DelayN.ar(sig, 0.001, 0.001);
				sig = sig * (1 + (fb * 100));
				sig = MojiDistort3.ar(sig, 0.5, 0.83, 3.88, 2.55, 3.85, 2.0, 1);
				fb = DelayN.ar(sig, 0.001, 0.001);
				sig = sig * (1 + (fb * 100));
				sig = MojiDistort2.ar(sig, 0.5, 1.83, 3.88, 5.55, 0.85, 8.0, 1);
				fb = DelayN.ar(sig, 0.001, 0.001);
				sig = sig.blend(LPF.ar(HPF.ar(WhiteNoise.ar, 2500), 10000), 0.1);
				sig = sig * (1 + (fb * 100));
				sig = MojiDistort2.ar(sig, 0.5, 0.83, 3.88, 2.55, 3.85, 2.0, 1);
				env = Env.perc(0.01, 0.05, \am.kr(1.0), -5).kr;
				sig = SinOsc.ar(scale[0] * [2, 3, 4, 5].choose + (env * 150) + (in * 6000) + (sig * 10000), 0, \mul.kr(1.0));
				fb = DelayN.ar(sig, 0.001, 0.001);
				sig = sig * (1 + (fb * 3.5));
				sig = MojiDistort2.ar(sig, 0.8, 0.81, 0.01, 0.25, 0.3, 0.2);
				sig = sig * (1 + (fb * 3.5));
				sig = MojiDistort2.ar(sig, 0.8, 0.2, 0.48, 0.1);
				sig = MojiDistort2.ar(sig, 0.8, 0.03, 0.88, 0.5, 0.5, 2.0, 1);
				sig = MojiCompressor.ar(sig, 0.4, 0.75, 1.9, 0.05, 0.04, 1.5);
				sig = MojiDistort2.ar(sig, 0.1, 0.01, 0.01, 0.01, 0.01, 0.01);


				env = Env.perc(0.01, 0.2, \am.kr(1.0), -7.0).kr(2);
				sig = sig * env * 1.95;
				LocalOut.ar(sig);
				sig = Pan2.ar(sig, \pan.kr(0));
				sig = sig * 0.5;
				sig = sig * 0.5;
				Out.ar(\out.kr(0), sig);
			}).add;
			);

			(SynthDef.new(\hat, {
				var env, sig;
				env = Env.perc(\atk.kr(0.01), \dec.kr(0.05), \am.kr(1.0)).kr(2);
				sig = Pulse.ar([scale[0], scale[0] + 0.35] * 4, 0.5, \mul.kr(1.0)).sum * 0.5;
				sig = SinOsc.ar(scale[0] * 8 * [1, 8, 14.8, 7.5, 7.75, 8.3, 8.33, 9, 10, 10.5, 10.05, 10.2, 13, 13.5, 12, 12.2, 12.3, 12.8, 11, 11.1], 0, \mul.kr(1.0)).sum * 0.1;
				sig = sig * env;
				sig = HPF.ar(sig, 2000);
				sig = sig.blend(HPF.ar(WhiteNoise.ar, 1500) * env, 0.06);
				sig = Pan2.ar(sig, \pan.kr(0.0)) * 0.7;
				sig = sig * 0.5;
				sig = sig * 0.5;
				Out.ar(\out.kr(0), sig);
			}).add;
			);

			(SynthDef.new(\perc, {
				var env, sig;
				env = Env.perc(\atk.kr(0.01), \dec.kr(0.15), \am.kr(1.0)).kr(2);
				sig = SinOsc.ar(scale[4] * 8 + (env * 100) + (fRatio * 500) + (tRatio + 500), 0, \mmul.kr(1.0));
				sig = SinOsc.ar(scale[4] * 4 + (sig * 500) + (env * 100), 0, \mul.kr(1.0));
				sig = sig * env;
				sig = Pan2.ar(sig, \pan.kr(0.0)) * 0.7;
				sig = sig * 0.5;
				sig = sig * 0.5;
				Out.ar(\out.kr(0), sig);
			}).add;
			);


			(SynthDef(\pluck, {
				var env, sig, mod, freq;
				env = Env.perc(\atk.kr(0.01), \dec.kr(0.5) + LFNoise2.kr(0.01, 0.9).abs, \am.kr(1.0)).kr(2);
				freq = \freq.kr(440);
				mod = SinOsc.ar(freq * [tRatio, fRatio].choose, 0, \mmul.kr(1.0));
				freq = freq + (mod * 2);
				sig = SinOsc.ar(freq + (mod * 400), 0, \mul.kr(1.0));
				sig = sig * env;
				sig = Pan2.ar(sig, \pan.kr(0.0));
				sig = sig * 0.5;
				sig = sig * 0.85;
				Out.ar(\out.kr(0), sig);
			}).add;
			);


			(Ndef(\acid, {
				var env, freq, sig, fb;
				env = Impulse.kr(time * [2, 4, 8, 4, 4, 4, 1].choose);
				env = EnvGen.kr(Env.perc(0.01, 0.25 + LFNoise2.kr(rrand(0.05, 1.5), 4.5).abs), env);
				freq = Impulse.kr(time * [2, 4, 8, 4, 4, 4].choose) * LFNoise2.kr(20.3, 7.15).abs.floor;
				freq = Demand.kr(freq, 0, Dseq(Array.fill(melody, {scale[rrand(0, 6)] * [0.25, 0.5, 1, 2].choose}), inf)) * 0.5;
				sig = SinOsc.ar(freq, 0, 0.4);
				sig = sig.blend(Saw.ar(freq, 0.4), rrand(0.0, 1.0)) * 0.8;
				sig = sig.blend(Pulse.ar(freq, 0.5, 0.4), rrand(0.0, 0.8)) * 0.7;
				fb = DelayN.ar(sig, 0.0002, 0.0002);
				sig = sig * (1 + (fb * rrand(0.0, 1.25))) * 0.8;
				sig = MojiDistort2.ar(sig, 0.4, 0.1, 0.2, 0.1, 0.1, 0.1);
				sig = RLPF.ar(sig, 50 + LFNoise2.kr(rrand(0.1, 0.5), 7000).abs, 0.2 + LFNoise2.kr(rrand(0.05, 0.45), 0.8).abs);
				sig = SinOsc.ar(freq, 0, 0.4).blend(sig, rrand(0.0, 1.0));
				sig = sig.blend(Saw.ar(freq, 0.4), rrand(0.0, 1.0)) * 0.8;
				sig = sig.blend(Pulse.ar(freq, 0.5, 0.4), rrand(0.0, 0.8)) * 0.7;
				sig = RLPF.ar(sig, 50 + LFNoise2.kr(rrand(0.1, 0.5), 7000).abs, 0.2 + LFNoise2.kr(rrand(0.05, 0.45), 0.8).abs);
				sig = sig * (1 + (fb * rrand(0.0, 1.25))) * 0.8;
				sig = MojiDistort2.ar(sig, 0.4, 0.1, 0.2, 0.1, 0.1, 0.1) * 0.85;
				sig = sig * env * rrand(0.6, 1.05);
				sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.5, 0.9));
				sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.35, 0.8));
				sig = Pan2.ar(sig, LFNoise2.kr(rrand(0.15, 0.7), 0.3));
				sig = sig * 0.7;
				SendReply.ar(Impulse.ar(0.3), '/acid', sig);
				sig;
			}));

			(Ndef(\lead, {
				var env, freq, sig, fb;
				env = Impulse.kr(time * [2, 4, 1, 2, 1, 0.5, 0.25, 1, 1, 2, 1, 1, 1, 0.5, 0.25, 1, 1, 2, 1, 1, 1, 0.5, 0.25, 1, 1].choose) * LFNoise2.kr(18.3, 6.15).abs.floor;
				env = EnvGen.kr(Env.perc(0.01, 0.5 + LFNoise2.kr(rrand(0.05, 1.5), 1.05).abs), env);
				freq = Impulse.kr(time * [2, 4, 4, 2, 1, 0.5, 0.25, 12, 4, 8, 4, 4, 4].choose) * LFNoise2.kr(3.3, 5.15).abs.floor;
				freq = Demand.kr(freq, 0, Dseq(Array.fill(melody, {scale[rrand(0, 6)] * [4, 0.5, 1, 2].choose}), inf) * Drand([0.5, 1], inf)) * 2;
				sig = SinOsc.ar(freq, 0, 0.4);
				fb = DelayN.ar(sig, 0.0002, 0.0002);
				sig = sig * (1 + (fb * rrand(0.0, 0.5)));
				sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.2, 0.1, 0.1, 0.1);
				sig = sig * (1 + (fb * rrand(0.0, 0.5)));
				sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.2, 0.1, 0.1, 0.1) * 0.6;
				sig = sig * env;
				sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.15, 0.9));
				sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.25, 0.9));
				sig = Pan2.ar(sig, LFNoise2.kr(rrand(0.15, 0.7), 0.3)) * 0.5;
				sig = sig * 0.5;
				sig = sig * 0.85;
				SendReply.ar(Impulse.ar(0.3), '/lead', sig);
				sig;
			}));


			(Ndef(\lead2, {
				var env, freq, sig, fb;
				env = Impulse.kr(time * [2, 0.5, 2, 2, 1, 0.5, 0.25, 1].choose) * LFNoise2.kr(20.3, 7.1).abs.floor;
				env = EnvGen.kr(Env.perc(0.01, 0.5 + LFNoise2.kr(rrand(0.05, 1.15), 1.5).abs), env);
				freq = Impulse.kr(time * [2, 4, 4, 2, 1, 0.5, 0.25, 12, 4, 8, 4, 4, 4].choose) * LFNoise2.kr(8.3, 5.15).abs.floor;
				freq = Demand.kr(freq, 0, Dseq(Array.fill(tSig * [2, 4, 8].choose, {scale[rrand(0, 6)] * [4, 0.5, 1, 2].choose}), inf));
				sig = SinOsc.ar(freq, 0, 0.4);
				fb = DelayN.ar(sig, 0.0002, 0.0002);
				sig = sig * (1 + (fb * rrand(0.0, 0.5)));
				sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.2, 0.1, 0.1, 0.1);
				sig = sig * (1 + (fb * rrand(0.0, 0.5)));
				sig = MojiDistort2.ar(sig, 0.45, 0.1, 0.2, 0.1, 0.1, 0.1) * 0.6;
				sig = sig * env;
				sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.15, 0.9));
				sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.25, 0.9));
				sig = Pan2.ar(sig, LFNoise2.kr(rrand(0.15, 0.7), 0.3)) * 0.5;
				sig = sig * 0.5;
				sig = sig * 0.85;
				SendReply.ar(Impulse.ar(0.3), '/lead2', sig);
				sig;
			}));

			(Ndef(\lead3, {
				var env, freq, sig, fb;
				env = Impulse.kr(time * [2, 4, 1, 2, 1, 0.5, 0.25, 1, 1, 2, 1, 1, 1, 0.5, 0.25, 1, 1, 2, 1, 1, 1, 0.5, 0.25, 1, 1].choose) * LFNoise2.kr(18.3, 6.15).abs.floor;
				env = EnvGen.kr(Env.perc(0.01, 0.5 + LFNoise2.kr(rrand(0.05, 1.5), 1.05).abs), env);
				freq = Impulse.kr(time * [2, 4, 4, 2, 1, 0.5, 0.25, 12, 4, 8, 4, 4, 4].choose) * LFNoise2.kr(12.3, 8.15).abs.floor;
				freq = Demand.kr(freq, 0, Dseq(Array.fill(melody, {scale[rrand(0, 6)] * [4, 0.5, 1, 2].choose}), inf) * Drand([0.5, 1, 2, 1, 1, 2], inf)) * 2;
				sig = SinOsc.ar(freq, 0, 0.4);
				fb = DelayN.ar(sig, 0.0002, 0.0002);
				sig = sig * (1 + (fb * rrand(0.0, 0.5)));
				sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.2, 0.1, 0.1, 0.1);
				sig = sig * (1 + (fb * rrand(0.0, 0.5)));
				sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.2, 0.1, 0.1, 0.1) * 0.6;
				sig = sig * env;
				sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.15, 0.9));
				sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.25, 0.9));
				sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 5000), 1.0, 0.8, 0.2).blend(sig, rrand(0.15, 0.95));
				sig = Pan2.ar(sig, LFNoise2.kr(rrand(0.15, 0.7), 0.3)) * 0.5;
				sig = sig * 0.5;
				sig = sig * 0.85;

				sig;
			}));

			drumDur = [0.25, 0.5].choose;

			Pdef(\kick, Pbind(
				\instrument, Pseq(kickArray, inf),
				\dur, drumDur,
				\mul, 0.4,
				\out, [Pseq([0, 0, 0, ~reverb, 0, 0, ~distortion, 0, 0, ~reverb, ~distortion, 0, 0, ~distortion, 0, ~reverb], inf), Pseq([0, 0, 0, ~reverb, 0, 0, ~distortion, 0, 0, ~reverb, ~distortion, 0, 0, ~distortion, 0, ~reverb], inf), Pseq([0, 0, 0, ~distortion, 0, 0, ~reverb, 0, 0, ~distortion, ~reverb, 0, 0, ~reverb, 0, ~distortion], inf), Pseq([0, ~reverb, 0, ~distortion, 0, 0, ~reverb, 0, 0, ~distortion, ~reverb, 0, 0, ~reverb, 0, ~distortion], inf), 0].choose,
				\pan, [Pseq([0, 0, 0, -1, 0, 0, 0.3, 0, 0, 0.5, 0, 0, 0.5, 0, 1, 0, Pwhite(-0.3, 0.3, 16)], inf), 0].choose
			));

			Pdef(\snare, Pbind(
				\instrument, Pseq(snareArray, inf),
				\dur, drumDur,
				\mul, 0.6,
				\pan, Pseq([-0.4, -0.3, -0.3, 0, 0, 0.2, 0.2, 0.2, 0.2, 0.2], inf),
			));


			Pdef(\snare2, Pbind(
				\instrument, Pseq(snare2Array, inf),
				\dur, drumDur,
				\mul, 0.95,
				\pan, Pwhite(-1.0, 1.0, inf),
				\out, ~distortion
			));


			Pdef(\hat, Pbind(
				\instrument, Pseq(hatArray, inf),
				\dur, drumDur * [Pseq([0.33, 0.33, 0.34], inf) * 2, 0.4, 0.5, 1, 1, 1, 2].choose,
				\dec, Pseq([0.1, 0.2, 0.025, 0.9, 0.025, 0.05, 0.1, 0.2, 0.4, 0.025, 0.1], inf),
				\mul, 0.35,
				\pan, Pseq([-0.3, 0, 0, 0.4, 0.4, 0.5, -0.8], inf),
				\out, ~reverb
			));

			Pdef(\pad, Pbind(
				\instrument, \pad,
				\dur, [4, 8, 2].choose,
				\atk, 3.1,
				\dec, 3.5,
				\freq, Pseq(chords, inf) * 4,
				\mmul, Pwhite(0.01, 5.5, inf),
				\mul, 0.1,
				\am, 0.4,
				\pan, Pseq([-0.8, -0.4, 0, Pwhite(-0.4, 0.2, Pwhite(1, 3, 1)), 0.2, 0.9, Pwhite(-0.8, 1.0, Pwhite(1, 4, 1))], inf) * 0.8
			));

			Pdef(\pluck, Pbind(
				\instrument, \pluck,
				\dur, Pseq([[0.25, 0.25, 0.5, 1, 0.25, 0.25, 0.25, 0.125, 0.125], [1, 0.5, 0.25, 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.5, 0.125, 0.125, 0.125, 0.125], [0.25, 0.25, 0.5, 0.25, 0.25, 1, 0.25, 0.25, 0.125, 0.125, 0.125, 0.125]].choose, inf) * [2, 4, 1, 2, 2].choose,
				\freq, Pseq(Array.fill([melody, rrand(3, 20)].choose, {scale[rrand(0, 6)]}), inf) * Prand([1, 2, 2, 2, 2, 4, 4, 2], inf),
				\dec, Pwhite(rrand(0.4, 0.8), rrand(0.81, 2.5), inf),
				\mul, 0.1,
				\out, Pseq([~reverb, ~reverb, ~reverb, ~distortion, ~reverb, ~reverb, ~distortion, Pseq([~reverb], 8)], inf)
			));


			Pdef(\perc, Pbind(
				\instrument, Pseq(percArray, inf),
				\dur, drumDur,
				\atk, Pwhite(0.001, 0.025, inf),
				\dec, Pwhite(0.05, 0.35, inf),
				\mul, 0.5,
				\out, Pseq([0, 0, 0, ~reverb, 0, 0, 0, 0, ~distortion], inf),
				\pan, Pwhite(-0.5, 0.5, inf)
			));

			OSCdef(\acid, {
				arg sig;
				~aC = (sig[3].abs * 20).clip2(1.0);
			}, '/acid');

			OSCdef(\lead, {
				arg sig;
				~bC = (sig[3].abs * 20).clip2(1.0);
			}, '/lead');

			OSCdef(\lead2, {
				arg sig;
				~aC = (sig[3].abs * 20).clip2(1.0);
			}, '/lead2');

			Ndef(\visual, {
				var sig;
				sig = [In.ar(0, 2).sum, Ndef(\acid).ar.sum, Ndef(\lead).ar.sum, Ndef(\lead2).ar.sum, Ndef(\lead3).ar.sum].sum;
				sig = [sig, DelayN.ar(sig, 0.025, 0.025)];
				Out.ar(~visual, sig);
				sig = sig * 0.0001;
				Out.ar(~visual, sig);
			});


			Ndef(\reverb).play;
			Ndef(\distortion).play;


			Ndef(\acid).play;
			Ndef(\lead).play;
			Ndef(\lead2).play;
			Ndef(\lead3).play;
			Pdef(\pad).play(clock);
			Pdef(\kick).play(clock);
			Pdef(\snare).play(clock);
			Pdef(\snare2).play(clock);
			Pdef(\hat).play(clock);
			Pdef(\pluck).play(clock);
			Pdef(\perc).play(clock);
			Ndef(\visual).free;
			Ndef(\visual).play;





			if(drumBool <= 0){
				Pdef(\kick).stop;
				Pdef(\snare).stop;
				Pdef(\hat).stop;
				Pdef(\snare2).stop;
			};
			if(acidBool <= 0){
				Ndef(\acid).free;
				if([-1, 0, 1].choose > 0){
					Ndef(\lead3).free;
				};
			};
			if(lead2Bool <= 0){
				Ndef(\lead2).free;
				if([-1, 0, 1].choose > 0){
					Ndef(\lead3).free;
				};
			};
			if(padBool <= 0){
				Pdef(\pad).stop;
			};
			if(kickBool <= 0){
				Pdef(\kick).stop;
			};
			if(snareBool <= 0){
				Pdef(\snare).stop;
			};
			if(snare2Bool <= 0){
				Pdef(\snare).stop;
			};
			if(hatBool <= 0){
				Pdef(\hat).stop;
			};
			if(pluckBool <= 0){
				Pdef(\pluck).stop;
			};
			if(percBool <= 0){
				Pdef(\perc).stop;
			};
		};




		Task({



			loop{

				scope.scopeView.waveColors_([Color(~aC, ~bC, ~cC)]);

				wait(0.4);
			};
		}).play(AppClock);

		Task({
			loop{
				genLoop.();
				wait(tSig * [8, 4, 16, 32, 32, 16, 32, 16, 32, 64].choose);
			}
		}).play(clock);


	}

}




Livestream42_1 : Livestream {

	*play {
		var tuning, scale, tSig, clock, time, drumArray, kickArray, snareArray, snareNum, snare2Num, snare2Array, kickNum, index, drumDur, hatArray, genLoop, drumBool, acidBool, lead2Bool, melody, chords, fRatio, tRatio, padBool, kickBool, snareBool, snare2Bool, hatBool, tempBool, scaleBool, pluckBool, scope, percArray, percNum, percBool, bassBool, repattern, acidR, first, chordBool, tSigBool, cD;


		~visual = Bus.audio(Server.local, 2);
		~reverb = Bus.audio(Server.local, 2);
		~distortion = Bus.audio(Server.local, 2);


		scope = Server.local.scope;
		scope.bus_(~visual);


		~aC = 0.5;
		~bC = 0.5;
		~cC = 0.5;
		first = 1;


		genLoop = {


			scaleBool = rrand(-8, 2);
			if((scaleBool >= 1) || (first >= 1)){
				~tuning = TuningArray.edo(rrand(45.5, 52.8), 38);
				tuning = ~tuning;
				~scale = [tuning[0], tuning[6], tuning[11], tuning[16], tuning[21], tuning[[22, 25, 25, 28, 28, 28, 28, 23, 25, 28].choose], tuning[33]];
				scale = ~scale;
			};
			tuning = ~tuning;
			scale = ~scale;
			fRatio = scale[4]/scale[0];
			tRatio = scale[2]/scale[0];

			tempBool = rrand(-8, 2);
			if((tempBool >= 1)|| (first >= 1)){

				~time = rrand(60.0, 125.0)/60;
				time = ~time;
				~clock = TempoClock(time);
				clock = ~clock;
			};
			tSigBool = rrand(-9, 2);
			if((tSigBool >= 1) || (first >= 1)){
				~tSig = rrand(3, 13);
				tSig = ~tSig;
			};
			tSig = ~tSig;
			time = ~time;
			clock = TempoClock(time);
			drumArray = Array.fill(tSig * [4, 8, 16].choose, {rrand(0, 4)});
			hatArray = Array.fill(drumArray.size, {rrand(0, 1)});
			kickNum = drumArray[0];
			if(kickNum == 0){
				snareNum = 1;
			}{
				snareNum = 0;
			};

			snare2Num = 2;
			if(kickNum == 2){
				snare2Num = 1;
			};
			percNum = 3;
			if(kickNum == 3){
				percNum = 1;
			};

			drumBool = rrand(-2, 9);
			acidBool = rrand(-2, 3);
			lead2Bool = rrand(-2, 3);
			padBool = rrand(-2, 3);
			kickBool = rrand(-1, 4);
			snareBool = rrand(-1, 4);
			snare2Bool = rrand(-1, 4);
			hatBool = rrand(-1, 4);
			pluckBool = rrand(-2, 3);
			percBool = rrand(-2, 3);
			bassBool = rrand(-1, 3);
			repattern = rrand(-5, 3);
			chordBool = rrand(-3, 4);

			if(bassBool >= 1){
				acidR = 2;
				if(repattern <= 0){
					(Ndef(\acid, {
						var env, freq, sig, fb;
						env = Impulse.kr(time * [2, 4, 8, 4, 4, 4, 1].choose);
						env = EnvGen.kr(Env.perc(0.01, 0.25 + LFNoise2.kr(rrand(0.05, 1.5), 4.5).abs), env);
						freq = Impulse.kr(time * [2, 4, 8, 4, 4, 4].choose) * LFNoise2.kr(20.3, 7.15).abs.floor;
						freq = Demand.kr(freq, 0, Dseq(Array.fill(melody, {scale[rrand(0, 6)] * [0.25, 0.5, 1, 2].choose}), inf)) * 0.5 * acidR;
						sig = SinOsc.ar(freq, 0, 0.4);
						sig = sig.blend(Saw.ar(freq, 0.4), rrand(0.0, 1.0)) * 0.8;
						sig = sig.blend(Pulse.ar(freq, 0.5, 0.4), rrand(0.0, 0.8)) * 0.7;
						fb = DelayN.ar(sig, 0.0002, 0.0002);
						sig = sig * (1 + (fb * rrand(0.0, 1.25))) * 0.8;
						sig = MojiDistort2.ar(sig, 0.4, 0.1, 0.2, 0.1, 0.1, 0.1);
						sig = RLPF.ar(sig, 50 + LFNoise2.kr(rrand(0.1, 0.5), 7000).abs, 0.2 + LFNoise2.kr(rrand(0.05, 0.45), 0.8).abs);
						sig = SinOsc.ar(freq, 0, 0.4).blend(sig, rrand(0.0, 1.0));
						sig = sig.blend(Saw.ar(freq, 0.4), rrand(0.0, 1.0)) * 0.8;
						sig = sig.blend(Pulse.ar(freq, 0.5, 0.4), rrand(0.0, 0.8)) * 0.7;
						sig = RLPF.ar(sig, 50 + LFNoise2.kr(rrand(0.1, 0.5), 7000).abs, 0.2 + LFNoise2.kr(rrand(0.05, 0.45), 0.8).abs);
						sig = sig * rrand(0.95, 0.6);
						sig = sig * (1 + (fb * rrand(0.0, 1.25))) * 0.8;
						sig = MojiDistort2.ar(sig, 0.4, 0.1, 0.2, 0.1, 0.1, 0.1) * 0.85;
						sig = sig * env * rrand(0.6, 1.05);
						sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.5, 0.9));
						sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.35, 0.8));
						sig = Pan2.ar(sig, LFNoise2.kr(rrand(0.15, 0.7), 0.3));
						sig = sig * 0.7;
						sig = sig * 0.45;
						SendReply.ar(Impulse.ar(0.3), '/acid', sig);
						sig;
					}));
				};
			}{
				acidR = 1;
			};


			index = 0;
			kickArray = Array.fill(drumArray.size, {
				var sym;
				if((drumArray[index] == kickNum) || (drumArray[index] == 4)){
					sym = \kick;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});

			index = 0;
			snareArray = Array.fill(drumArray.size, {
				var sym;
				if(drumArray[index] == snareNum){
					sym = \snare;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});

			index = 0;
			snare2Array = Array.fill(drumArray.size, {
				var sym;
				if(drumArray[index] == snare2Num){
					sym = \snare2;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});

			index = 0;
			hatArray = Array.fill(hatArray.size, {
				var sym;
				if(hatArray[index] == 1){
					sym = \hat;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});

			index = 0;
			percArray = Array.fill(drumArray.size, {
				var sym;
				if(drumArray[index] == percNum){
					sym = \perc;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});




			melody = [tSig * [1, 2, 4].choose, tSig * [1, 2, 4].choose, rrand(3, 28)].choose;

			chords = [[[scale[0], scale[2], scale[4]], [scale[0], scale[2], scale[4]], [scale[0], scale[2], scale[4]], [scale[0], scale[2], scale[4]]],
				[[scale[2], scale[4], scale[6]], [scale[2], scale[4], scale[6]], [scale[2], scale[4], scale[6]], [scale[2], scale[4], scale[6]]],
				[[scale[0], scale[2], scale[4]], [scale[4], scale[6], scale[1] * 2], [scale[3], scale[5], scale[0] * 2], [scale[2], scale[4], scale[6]]],
				[[scale[1], scale[3], scale[5]], [scale[4], scale[6], scale[1] * 2], [scale[0], scale[2], scale[4]], [scale[0], scale[2], scale[4]]],
				[[scale[2], scale[4], scale[6]], [scale[4], scale[6], scale[1] * 2], [scale[3], scale[5], scale[0] * 2], [scale[0], scale[2], scale[4]]]].choose;


			if((repattern >= 1) || (first >= 1)){

				first = 0;

				SynthDef.new(\bass, {
					var env, sig;
					env = Env.perc(\atk.kr(0.01), \dec.kr(2.0), \am.kr(1.0)).kr(2);
					sig = Pulse.ar(\freq.kr(440), 0.5, \mul.kr(1.0));
					sig = SinOsc.ar(\freq.kr, 0, \mul.kr).blend(sig, 0.4);
					sig = RLPF.ar(sig, 840 + (env * 2000), 0.85);
					sig = sig * env;
					sig = Pan2.ar(sig, \pan.kr(0));
					SendReply.ar(Impulse.ar(0.3), '/acid', sig);
					Out.ar(\out.kr(0), sig);
				}).add;




				(Ndef(\reverb, {
					var sig;
					sig = In.ar(~reverb, 2);
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 350), 1500), 1.0, 0.6, 0.3).blend(sig, rrand(0.1, 0.6));
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 350), 1500), 1.0, 0.6, 0.3).blend(sig, rrand(0.1, 0.6)) * 1.25;
					Out.ar(0, sig);
				}));

				Ndef(\reverb).fadeTime = 3.5;

				(Ndef(\distortion, {
					var sig;
					sig = In.ar(~distortion, 2);
					sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.1, 0.2, 0.1, 0.3);
					sig = MojiDistort2.ar(sig, 0.8, 0.1, 0.1, 0.2, 0.1, 0.3);
					sig = MojiDistort2.ar(sig, 0.3, 0.3, 0.1, 0.2, 0.1, 0.3);
					sig = MojiDistort2.ar(sig, 0.1, 0.01, 0.01, 0.01, 0.01, 0.01) * 0.6;
					Out.ar(0, sig);
				}));

				(SynthDef(\pad, {
					var env, sig, mod;
					env = Env.perc(\atk.kr(2.5), \dec.kr(2.0), \am.kr(1.0), [3.0, 2.0]).kr(2);
					mod = SinOsc.ar(\freq.kr(440) * fRatio * 2, 0, \mmul.kr(1.0));
					sig = SinOsc.ar(\freq.kr + (mod * 250) , (0 + (mod * 0.2 * env)).clip2(0.99), \mul.kr(1.0)) * 0.8;
					sig = sig.blend(Saw.ar(\freq.kr, \mul.kr), 0.1);
					sig = Pan2.ar(sig * env, \pan.kr(0.0));
					sig = sig * 0.5;
					sig = sig * 0.45;
					SendReply.ar(Impulse.ar(0.3), '/lead', sig);
					Out.ar(\out.kr(0), sig);
				}).add;
				);

				(SynthDef(\kick, {
					var env, sig;
					env = Env.perc(0.01, 0.38, \am.kr(1.0), -5.5).kr(2);
					sig = SinOsc.ar(0.3 + (env * 100), 0, \mul.kr(1.0));sig = sig * 0.5;
					sig = sig * env * 1.1;
					sig = ((sig * 2).floor * 0.5).blend(sig, 0.975 + rrand(0.0, 0.025));
					sig = MojiDistort2.ar(sig, 0.35, 0.2, 3);
					sig = MojiCompressor.ar(sig, 0.5, 0.7, 1.5, 0.05, 0.03, 1.35);
					sig = MojiDistort2.ar(sig, 0.3, 0.01, 0.01, 0.02, 0.1, 0.1);
					sig = Pan2.ar(sig, \pan.kr(0));
					sig = MojiDistort2.ar(sig, 0.4, 0.03, 0.08, 0.1);
					sig = MojiDistort2.ar(sig, 0.3, 0.03, 0.08, 0.15, 0.5, 1);
					sig = ((sig * 3).floor * 0.25).blend(sig, (0.975 + rrand(0.0, 0.025) * 1.4).clip2(1.0));
					sig = sig * env * 0.8;
					sig = MojiDistort2.ar(sig, 0.9, 0.02, 0.02, 0.02, 0.02, 1);
					sig = RLPF.ar(sig, 2000 + (env * 1500), 0.5 + (env * 0.4));
					sig = MojiDistort2.ar(sig, 0.8, 0.29, 0.25, 0.25, 0.8, 2.5) * 3;
					sig = Limiter.ar(sig, 1.0) * 0.725;
					sig = sig * 0.5;
					sig = sig * 0.685;
					sig = sig * 0.45;
					SendReply.ar(Impulse.ar(0.3), '/lead2', sig);
					Out.ar(\out.kr(0), sig * 0.1);
					Out.ar(0, sig * 0.9);
				}).add;
				);


				(SynthDef(\snare, {
					var env, sig;
					env = Env.perc(0.01, 0.05, \am.kr(1.0), -5).kr;
					sig = SinOsc.ar(scale[0] * 4 + (env * 350) + WhiteNoise.ar(rrand(0.0, 800.0) + (rrand(0.0, 1500.0) * env)), 0, \mul.kr(1.0));
					sig = sig.blend(PinkNoise.ar.blend(WhiteNoise.ar, rrand(0.0, 1.0)), rrand(0.0, 0.065));
					sig = HPF.ar(sig, 300);
					sig = LPF.ar(sig, 7800);
					env = Env.perc(0.01, 0.25, \am.kr(1.0), -7.0).kr(2);
					sig = sig * env * rrand(0.6, 0.8);

					sig = MojiDistort2.ar(sig, rrand(0.1, 0.35), 0.2, 3);
					sig = MojiCompressor.ar(sig, 0.8, 0.65, 3.9, 0.02, 0.04, 1.35);
					sig = MojiDistort2.ar(sig, rrand(0.05, 0.3), 0.01, 0.01, 0.05, 0.1, 0.1);
					sig = sig * 0.17;
					sig = Pan2.ar(sig, \pan.kr(0));
					sig = MojiDistort3.ar(sig, 0.3, 0.03, 0.08, 0.1);
					sig = MojiDistort3.ar(sig, 0.1, 0.03, 0.08, 0.1, 0.5, 1);

					sig = sig * 0.5;
					sig = sig * 0.5;
					sig = sig * 0.45;
					SendReply.ar(Impulse.ar(0.3), '/lead', sig);
					Out.ar(\out.kr(0), sig) * 0.5;
					Out.ar(~reverb, sig * 0.15);
				}).add;
				);


				(SynthDef(\snare2, {
					var env, sig, in, fb;
					in = LocalIn.ar;
					env = Env.perc(0.01, 0.05, \am.kr(1.0), -5).kr;
					sig = SinOsc.ar(scale[0] * 5 + (env * 150) + (in * 10000 * env * 2), 0, \mul.kr(1.0));

					env = Env.perc(0.01, 0.4, \am.kr(1.0), -7.0).kr(2);
					fb = DelayN.ar(sig, 0.001, 0.001);
					sig = sig * (1 + (fb * 3.5));
					fb = DelayN.ar(sig, 0.001, 0.001);
					sig = sig * (1 + (fb * 100));
					sig = MojiDistort3.ar(sig, 0.5, 0.83, 3.88, 2.55, 3.85, 2.0, 1);
					fb = DelayN.ar(sig, 0.001, 0.001);
					sig = sig * (1 + (fb * 100));
					sig = MojiDistort2.ar(sig, 0.5, 1.83, 3.88, 5.55, 0.85, 8.0, 1);
					fb = DelayN.ar(sig, 0.001, 0.001);
					sig = sig.blend(LPF.ar(HPF.ar(WhiteNoise.ar, 2500), 10000), 0.1);
					sig = sig * (1 + (fb * 100));
					sig = MojiDistort2.ar(sig, 0.5, 0.83, 3.88, 2.55, 3.85, 2.0, 1);
					env = Env.perc(0.01, 0.05, \am.kr(1.0), -5).kr;
					sig = SinOsc.ar(scale[0] * [2, 3, 4, 5].choose + (env * 150) + (in * 6000) + (sig * 10000), 0, \mul.kr(1.0));
					fb = DelayN.ar(sig, 0.001, 0.001);
					sig = sig * (1 + (fb * 3.5));
					sig = MojiDistort2.ar(sig, 0.8, 0.81, 0.01, 0.25, 0.3, 0.2);
					sig = sig * (1 + (fb * 3.5));
					sig = MojiDistort2.ar(sig, 0.8, 0.2, 0.48, 0.1);
					sig = MojiDistort2.ar(sig, 0.8, 0.03, 0.88, 0.5, 0.5, 2.0, 1);
					sig = MojiCompressor.ar(sig, 0.4, 0.75, 1.9, 0.05, 0.04, 1.5);
					sig = MojiDistort2.ar(sig, 0.1, 0.01, 0.01, 0.01, 0.01, 0.01);


					env = Env.perc(0.01, 0.2, \am.kr(1.0), -7.0).kr(2);
					sig = sig * env * 1.95;
					LocalOut.ar(sig);
					sig = Pan2.ar(sig, \pan.kr(0));
					sig = sig * 0.5;
					sig = sig * 0.5;
					sig = sig * 0.45;
					Out.ar(\out.kr(0), sig);
				}).add;
				);

				(SynthDef.new(\hat, {
					var env, sig;
					env = Env.perc(\atk.kr(0.01), \dec.kr(0.05), \am.kr(1.0)).kr(2);
					sig = Pulse.ar([scale[0], scale[0] + 0.35] * 4, 0.5, \mul.kr(1.0)).sum * 0.5;
					sig = SinOsc.ar(scale[0] * 8 * [1, 8, 14.8, 7.5, 7.75, 8.3, 8.33, 9, 10, 10.5, 10.05, 10.2, 13, 13.5, 12, 12.2, 12.3, 12.8, 11, 11.1], 0, \mul.kr(1.0)).sum * 0.1;
					sig = sig * env;
					sig = HPF.ar(sig, 2000);
					sig = sig.blend(HPF.ar(WhiteNoise.ar, 1500) * env, 0.06);
					sig = Pan2.ar(sig, \pan.kr(0.0)) * 0.7;
					sig = sig * 0.5;
					sig = sig * 0.5;
					sig = sig * 0.45;
					Out.ar(\out.kr(0), sig);
				}).add;
				);

				(SynthDef.new(\perc, {
					var env, sig;
					env = Env.perc(\atk.kr(0.01), \dec.kr(0.05), \am.kr(1.0)).kr(2);
					sig = SinOsc.ar(scale[4] * 8 + (env * 100) + (fRatio * 500) + (tRatio + 500), 0, \mmul.kr(1.0));
					sig = SinOsc.ar(scale[4] * 2 + (sig * 5000) + (env * 100), 0, \mul.kr(1.0));
					sig = sig * env;
					sig = LPF.ar(sig, 1000);
					sig = Pan2.ar(sig, \pan.kr(0.0)) * 0.4;
					sig = sig * 0.5;
					sig = sig * 0.35;
					sig = sig * 0.45;
					Out.ar(\out.kr(0), sig);
				}).add;
				);


				(SynthDef(\pluck, {
					var env, sig, mod, freq;
					env = Env.perc(\atk.kr(0.01), \dec.kr(0.5) + LFNoise2.kr(0.01, 0.9).abs, \am.kr(1.0)).kr(2);
					freq = \freq.kr(440);
					mod = SinOsc.ar(freq * [tRatio, fRatio].choose, 0, \mmul.kr(1.0));
					freq = freq + (mod * 2);
					sig = SinOsc.ar(freq + (mod * 400), 0, \mul.kr(1.0));
					sig = sig.blend(Saw.ar(freq, \mul.kr), 0.2);
					sig = sig * env;
					sig = Pan2.ar(sig, \pan.kr(0.0));
					sig = sig * 0.5;
					sig = sig * 0.85;
					sig = sig * 0.45;
					SendReply.ar(Impulse.ar(0.3), '/lead2', sig);
					Out.ar(\out.kr(0), sig);
				}).add;
				);


				(Ndef(\acid, {
					var env, freq, sig, fb;
					env = Impulse.kr(time * [2, 4, 8, 4, 4, 4, 1].choose);
					env = EnvGen.kr(Env.perc(0.01, 0.25 + LFNoise2.kr(rrand(0.05, 1.5), 4.5).abs), env);
					freq = Impulse.kr(time * [2, 4, 8, 4, 4, 4].choose) * LFNoise2.kr(20.3, 7.15).abs.floor;
					freq = Demand.kr(freq, 0, Dseq(Array.fill(melody, {scale[rrand(0, 6)] * [0.25, 0.5, 1, 2].choose}), inf)) * 0.5 * acidR;
					sig = SinOsc.ar(freq, 0, 0.4);
					sig = sig.blend(Saw.ar(freq, 0.4), rrand(0.0, 1.0)) * 0.8;
					sig = sig.blend(Pulse.ar(freq, 0.5, 0.4), rrand(0.0, 0.8)) * 0.7;
					fb = DelayN.ar(sig, 0.0002, 0.0002);
					sig = sig * (1 + (fb * rrand(0.0, 1.25))) * 0.8;
					sig = MojiDistort2.ar(sig, 0.4, 0.1, 0.2, 0.1, 0.1, 0.1);
					sig = RLPF.ar(sig, 50 + LFNoise2.kr(rrand(0.1, 0.5), 7000).abs, 0.2 + LFNoise2.kr(rrand(0.05, 0.45), 0.8).abs);
					sig = SinOsc.ar(freq, 0, 0.4).blend(sig, rrand(0.0, 1.0));
					sig = sig.blend(Saw.ar(freq, 0.4), rrand(0.0, 1.0)) * 0.8;
					sig = sig.blend(Pulse.ar(freq, 0.5, 0.4), rrand(0.0, 0.8)) * 0.7;
					sig = RLPF.ar(sig, 50 + LFNoise2.kr(rrand(0.1, 0.5), 7000).abs, 0.2 + LFNoise2.kr(rrand(0.05, 0.45), 0.8).abs);
					sig = sig * (1 + (fb * rrand(0.0, 1.25))) * 0.8;
					sig = sig * rrand(0.95, 0.6);
					sig = MojiDistort2.ar(sig, 0.4, 0.1, 0.2, 0.1, 0.1, 0.1) * 0.85;
					sig = sig * env * rrand(0.6, 1.05);
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.5, 0.9));
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.35, 0.8));
					sig = Pan2.ar(sig, LFNoise2.kr(rrand(0.15, 0.7), 0.3));
					sig = sig * 0.7;
					sig = sig * 0.45;
					SendReply.ar(Impulse.ar(0.3), '/acid', sig);
					sig;
				}));

				(Ndef(\lead, {
					var env, freq, sig, fb;
					env = Impulse.kr(time * [2, 4, 1, 2, 1, 0.5, 0.25, 1, 1, 2, 1, 1, 1, 0.5, 0.25, 1, 1, 2, 1, 1, 1, 0.5, 0.25, 1, 1].choose) * LFNoise2.kr(18.3, 6.15).abs.floor;
					env = EnvGen.kr(Env.perc(0.01, 0.5 + LFNoise2.kr(rrand(0.05, 1.5), 1.05).abs), env);
					freq = Impulse.kr(time * [2, 4, 4, 2, 1, 0.5, 0.25, 12, 4, 8, 4, 4, 4].choose) * LFNoise2.kr(3.3, 5.15).abs.floor;
					freq = Demand.kr(freq, 0, Dseq(Array.fill(melody, {scale[rrand(0, 6)] * [4, 0.5, 1, 2].choose}), inf) * Drand([0.5, 1], inf)) * 2;
					sig = SinOsc.ar(freq, 0, 0.4);
					fb = DelayN.ar(sig, 0.0002, 0.0002);
					sig = sig * (1 + (fb * rrand(0.0, 0.5)));
					sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.2, 0.1, 0.1, 0.1);
					sig = sig * (1 + (fb * rrand(0.0, 0.5)));
					sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.2, 0.1, 0.1, 0.1) * 0.6;
					sig = sig * env;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.15, 0.9));
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.25, 0.9));
					sig = Pan2.ar(sig, LFNoise2.kr(rrand(0.15, 0.7), 0.3)) * 0.5;
					sig = sig * 0.5;
					sig = sig * 0.85;
					sig = sig * 0.45;
					SendReply.ar(Impulse.ar(0.3), '/lead', sig);
					sig;
				}));

				(Ndef(\lead2, {
					var env, freq, sig, fb;
					env = Impulse.kr(time * [2, 4, 1, 2, 1, 0.5, 0.25, 1, 1, 2, 1, 1, 1, 0.5, 0.25, 1, 1, 2, 1, 1, 1, 0.5, 0.25, 1, 1].choose) * LFNoise2.kr(18.3, 6.15).abs.floor;
					env = EnvGen.kr(Env.perc(0.01, 0.5 + LFNoise2.kr(rrand(0.05, 1.5), 1.05).abs), env);
					freq = Impulse.kr(time * [2, 4, 4, 2, 1, 0.5, 0.25, 12, 4, 8, 4, 4, 4].choose) * LFNoise2.kr(3.3, 5.15).abs.floor;
					freq = Demand.kr(freq, 0, Dseq(Array.fill(melody, {scale[rrand(0, 6)] * [4, 0.5, 1, 2].choose}), inf) * Drand([0.5, 1], inf)) * 2;
					sig = SinOsc.ar(freq, 0, 0.4);
					fb = DelayN.ar(sig, 0.0002, 0.0002);
					sig = sig * (1 + (fb * rrand(0.0, 0.5)));
					sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.2, 0.1, 0.1, 0.1);
					sig = sig * (1 + (fb * rrand(0.0, 0.5)));
					sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.2, 0.1, 0.1, 0.1) * 0.6;
					sig = sig * env;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.15, 0.9));
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.25, 0.9));
					sig = Pan2.ar(sig, LFNoise2.kr(rrand(0.15, 0.7), 0.3)) * 0.5;
					sig = sig * 0.5;
					sig = sig * 0.85;
					sig = sig * 0.45;
					SendReply.ar(Impulse.ar(0.3), '/lead2', sig);
					sig;
				}));



				drumDur = [0.25, 0.5].choose;

				Pdef(\kick, Pbind(
					\instrument, Pseq(kickArray, inf),
					\dur, drumDur,
					\mul, 0.4 * 1.15,
					\out, [Pseq([0, 0, 0, ~reverb, 0, 0, ~distortion, 0, 0, ~reverb, ~distortion, 0, 0, ~distortion, 0, ~reverb], inf), Pseq([0, 0, 0, ~reverb, 0, 0, ~distortion, 0, 0, ~reverb, ~distortion, 0, 0, ~distortion, 0, ~reverb], inf), Pseq([0, 0, 0, ~distortion, 0, 0, ~reverb, 0, 0, ~distortion, ~reverb, 0, 0, ~reverb, 0, ~distortion], inf), Pseq([0, ~reverb, 0, ~distortion, 0, 0, ~reverb, 0, 0, ~distortion, ~reverb, 0, 0, ~reverb, 0, ~distortion], inf), 0].choose,
					\pan, [Pseq([0, 0, 0, -1, 0, 0, 0.3, 0, 0, 0.5, 0, 0, 0.5, 0, 1, 0, Pwhite(-0.3, 0.3, 16)], inf), 0].choose * rrand(0.0, 0.9);
				));

				Pdef(\snare, Pbind(
					\instrument, Pseq(snareArray, inf),
					\dur, drumDur,
					\mul, 0.72 * 1.15,
					\pan, Pseq([-0.4, -0.3, -0.3, 0, 0, 0.2, 0.2, 0.2, 0.2, 0.2], inf),
				));


				Pdef(\snare2, Pbind(
					\instrument, Pseq(snare2Array, inf),
					\dur, drumDur,
					\mul, 0.95 * 1.15,
					\pan, Pwhite(-1.0, 1.0, inf) * rrand(0.0, 1.0),
					\out, ~distortion
				));


				Pdef(\hat, Pbind(
					\instrument, Pseq(hatArray, inf),
					\dur, drumDur * [Pseq([0.33, 0.33, 0.34], inf) * 2, 0.4, 0.5, 1, 1, 1, 2].choose,
					\dec, Pseq([0.1, 0.2, 0.025, 0.9, 0.025, 0.05, 0.1, 0.2, 0.4, 0.025, 0.1], inf),
					\mul, 0.35 * 1.15,
					\pan, Pseq([-0.3, 0, 0, 0.4, 0.4, 0.5, -0.8], inf),
					\out, ~reverb
				));

				Pdef(\pad, Pbind(
					\instrument, \pad,
					\dur, cD = [4, 2, 1, 0.5].choose * tSig,
					\atk, 3.1,
					\dec, 2.825 * tSig,
					\freq, Pseq(chords, inf) * 4,
					\mmul, Pwhite(0.01, 5.5, inf),
					\mul, 0.03 * rrand(1.0, 1.2),
					\am, 0.37,
					\pan, Pseq([-0.8, -0.4, 0, Pwhite(-0.4, 0.2, Pwhite(1, 3, 1)), 0.2, 0.9, Pwhite(-0.8, 1.0, Pwhite(1, 4, 1))], inf) * rrand(0.0, 0.8)
				));

				Pdef(\bass, Pbind(
					\instrument, \bass,
					\dur, cD,
					\atk, 0.05,
					\dec, 2.5 * tSig,
					\freq, Pseq([chords[0][0], chords[1][0], chords[2][0], chords[3][0]], inf) * 0.5,
					\mmul, Pwhite(0.01, 5.5, inf),
					\mul, 0.3,
					\am, 0.4,
					\pan, 0
				));

				Pdef(\pluck, Pbind(
					\instrument, \pluck,
					\dur, Pseq([[0.25, 0.25, 0.5, 1, 0.25, 0.25, 0.25, 0.125, 0.125], [1, 0.5, 0.25, 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.5, 0.125, 0.125, 0.125, 0.125], [0.25, 0.25, 0.5, 0.25, 0.25, 1, 0.25, 0.25, 0.125, 0.125, 0.125, 0.125]].choose, inf) * [2, 4, 8, 4, 1, 2, 2].choose,
					\freq, Pseq(Array.fill([melody, rrand(3, 20)].choose, {scale[rrand(0, 6)]}), inf) * Prand([1, 2, 2, 2, 2, 4, 4, 8, 4, 4, 8, 2], inf) * 2,
					\dec, Pwhite(rrand(0.4, 0.8), rrand(0.81, 2.5), inf),
					\mul, 0.28,
					\out, ~reverb
				));

				Pdef(\chords, Pbind(
					\instrument, \pluck,
					\atk, [0.01, 0.01, 0.01, 0.01, 3].choose,
					\dur, cD,
					\dec, 2.125 * tSig,
					\mul, rrand(0.09, 0.14),
					\freq, Pseq(chords, inf) * [2, 4, 8, 4].choose,
				));


				Pdef(\perc, Pbind(
					\instrument, Pseq(percArray, inf),
					\dur, drumDur,
					\atk, Pwhite(0.001, 0.025, inf),
					\dec, Pwhite(0.05, 0.35, inf),
					\mul, 0.65,
					\out, ~reverb,
					\pan, Pwhite(-0.5, 0.5, inf),
				));

				OSCdef(\acid, {
					arg sig;
					~aC = (sig[3].abs * 35).clip2(1.0);
				}, '/acid');

				OSCdef(\lead, {
					arg sig;
					~bC = (sig[3].abs * 35).clip2(1.0);
				}, '/lead');

				OSCdef(\lead2, {
					arg sig;
					~aC = (sig[3].abs * 35).clip2(1.0);
				}, '/lead2');

				Ndef(\visual, {
					var sig;
					sig = [In.ar(0, 2).sum, Ndef(\acid).ar.sum, Ndef(\lead).ar.sum, Ndef(\lead2).ar.sum, Ndef(\lead3).ar.sum].sum;
					sig = [sig, DelayN.ar(sig, 0.025, 0.025)];
					Out.ar(~visual, sig);
					sig = sig * 0.0001;
					Out.ar(~visual, sig);
				});
			};


			Ndef(\reverb).play;
			Ndef(\distortion).play;


			Ndef(\acid).play;
			Ndef(\lead).play;
			Pdef(\bass).play(clock);
			Pdef(\pad).play(clock);
			Pdef(\kick).play(clock);
			Pdef(\snare).play(clock);
			Pdef(\snare2).play(clock);
			Pdef(\hat).play(clock);
			Pdef(\pluck).play(clock);
			Pdef(\perc).play(clock);
			Pdef(\chords).play(clock);






			if(drumBool <= 0){
				Pdef(\kick).stop;
				Pdef(\snare).stop;
				Pdef(\hat).stop;
				Pdef(\snare2).stop;
				Pdef(\perc).stop;
			};
			if(acidBool <= 0){
				Ndef(\acid).free;
			};
			if(lead2Bool <= 0){
				Ndef(\lead2).free;
			};
			if(padBool <= 0){
				Pdef(\pad).stop;
			}{
				Pdef(\chords).stop;
			};
			if(kickBool <= 0){
				Pdef(\kick).stop;
			};
			if(snareBool <= 0){
				Pdef(\snare).stop;
			};
			if(snare2Bool <= 0){
				Pdef(\snare).stop;
			};
			if(hatBool <= 0){
				Pdef(\hat).stop;
			};
			if(pluckBool <= 0){
				Pdef(\pluck).stop;
			};
			if(percBool <= 0){
				Pdef(\perc).stop;
			};
			if(bassBool <= 0){
				Pdef(\bass).stop;
			};
			if(chordBool <= 0){
				Pdef(\chords).stop;
			};

			Ndef(\visual).free;
			Ndef(\visual).play;

		};




		Task({



			loop{

				scope.scopeView.waveColors_([Color(~aC, ~bC, ~cC)]);

				wait(0.4);
			};
		}).play(AppClock);

		Task({
			loop{
				genLoop.();
				wait(tSig * [8, 4, 8, 4, 8, 8, 4, 4, 4, 16, 32, 8, 4, 4, 4, 8, 16, 8, 4, 8, 16].choose);
			}
		}).play(clock);
	}
}


Livestream43 : Livestream {

	*play {
		var root, tuning, scale, tempo, tMul, clock, tSig, gen, fR, tR, bassArray, pluckArray, pluck2Array, pluck2Melody, bassMelody, pluckMelody, bus1, bus2, bus3, main, first, synthArray, synthMelody, synth2Array, synth2Melody, synth3Array, synth3Melody, chords, chordBool, timeBool, scaleBool, repattern, scope;

		~aC = 1.0;
		~bC = 1.0;
		~cC = 1.0;

		"play twice ? weird bug".postln;


		if(~main.isNil){

			~main = Bus.audio(Server.local, 2);
			~bus1 = Bus.audio(Server.local, 2);
			~bus2 = Bus.audio(Server.local, 2);
			~bus3 = Bus.audio(Server.local, 2);
			~visual = Bus.audio(Server.local, 2);

		};

		first = 1;

		gen = {

			repattern = rrand(-5, 2);
			scaleBool = rrand(-13, 2);
			timeBool = rrand(-13, 2);
			chordBool = rrand(-7, 2);

			if((repattern >= 1) || (first >= 1)){

				if((scaleBool >= 1) || (first >= 1)){

					root = rrand(39.85, 47.5);
					tuning = TuningArray.edo(root, 38);
					scale = [tuning[0], tuning[7], tuning[12], tuning[16], tuning[23], tuning[[28, 29].choose], tuning[[34, 35].choose]];

				};


				if((timeBool >= 1) || (first >= 1)){
					tempo = rrand(33.0, 53.0)/60;
					tMul = 1/tempo;
					clock = TempoClock(tempo);
					tSig = rrand(3, 4);

				};
				fR = scale[4]/scale[0];
				tR = scale[2]/scale[0];




				bassArray = Array.fill(tSig * [8, 8, 4, 4, 2].choose, {[\bass, \bass, \rest, \rest, \rest].choose});
				pluckArray = Array.fill(tSig * [4, 8, 2].choose, {[\pluck, \rest, \rest, \rest, \rest].choose});
				pluck2Array = Array.fill(tSig * [4, 8, 2].choose, {[\pluck, \rest, \rest, \rest, \rest].choose});
				synthArray = Array.fill(tSig * [4, 8, 2].choose, {[\synth, \rest, \rest, \rest, \rest].choose});
				synth2Array = Array.fill(tSig * [4, 8, 2].choose, {[\synth, \rest, \rest, \rest, \rest].choose});
				synth3Array = Array.fill(tSig * [4, 8, 2].choose, {[\synth2, \rest, \rest, \rest, \rest].choose});

				bassMelody = Array.fill(bassArray.size, {scale.choose});
				pluckMelody = Array.fill(pluckArray.size, {scale.choose});
				pluck2Melody = Array.fill(pluckArray.size, {scale.choose});
				synthMelody = Array.fill(pluckArray.size, {scale.choose});
				synth2Melody = Array.fill(pluckArray.size, {scale.choose});
				synth3Melody = Array.fill(pluckArray.size, {scale.choose});

				if((chordBool >= 1) || (first >= 1)){

					chords = [[

						[scale[0], scale[4], scale[6]], [scale[5], scale[0], scale[2] * 2], [scale[3], scale[5], scale[0] * 2], [scale[4], scale[0] * 2, scale[2] * 2]],

					[[scale[2], scale[4], scale[6]], [scale[3], scale[5], scale[0]], [scale[0], scale[1], scale[4] * 0.5], [scale[0], scale[2], scale[4]]],

					[[scale[1], scale[3], scale[5]], [scale[4], scale[6], scale[1] * 2], [scale[0], scale[2], scale[4]], [scale[0], scale[2], scale[4]]],

					[[scale[2], scale[4], scale[6]], [scale[3], scale[5], scale[0]], [scale[4], scale[6], scale[1] * 2], [scale[0], scale[2], scale[4]]],

					[[scale[2], scale[4], scale[6]], [scale[5], scale[0] * 1, scale[2] * 2], [scale[1], scale[3], scale[5]], [scale[0], scale[2], scale[4]]],

					[[scale[3], scale[5], scale[0] * 2], [scale[4], scale[6], scale[1]], [scale[5], scale[0] * 2, scale[2] * 2], [scale[0], scale[2], scale[4]]],

					[[scale[3], scale[5], scale[0] * 2], [scale[6], scale[1] * 1, scale[3] * 2], [scale[2], scale[4], scale[6]], [scale[0], scale[2], scale[4]]],

					[[scale[4], scale[6], scale[1] * 2], [scale[5], scale[0] * 2, scale[2]], [scale[6], scale[1] * 2, scale[3] * 2], [scale[0], scale[2], scale[4]]],

					[[scale[2], scale[4], scale[6]], [scale[5], scale[0] * 1, scale[2] * 2], [scale[1], scale[3], scale[5]], [scale[1], scale[3], scale[5]]],

					[[scale[3], scale[5], scale[0] * 2], [scale[4], scale[6], scale[1]], [scale[5], scale[0] * 2, scale[2] * 2], [scale[1], scale[3], scale[5]]],

					[[scale[3], scale[5], scale[0] * 2], [scale[6], scale[1] * 1, scale[3] * 2], [scale[2], scale[4], scale[6]], [scale[2], scale[4], scale[6]]],

					[[scale[4], scale[6], scale[1] * 2], [scale[5], scale[0] * 2, scale[2]], [scale[6], scale[1] * 2, scale[3] * 2], [scale[2], scale[4], scale[6]]]



					].choose;
				};



				SynthDef(\bass, {
					var env, mod, sig;
					env = Env.perc(\atk.kr(0.01), \dec.kr(1), \am.kr(1.0)).kr(2);
					mod = SinOsc.ar(\freq.kr(440) * fR * 2, 0, \mmul.kr(1.0));
					sig = SinOsc.ar(\freq.kr + (mod * 5.0), 0, \mul.kr(1.0));
					sig = sig.blend(Pulse.ar(\freq.kr, 0.7, \mul.kr), 0.1);
					sig = RLPF.ar(sig, 1000, 0.89);
					sig = sig * env;
					sig = Pan2.ar(sig, \pan.kr(0));
					Out.ar(\out.kr(0), sig);
				}).add;

				SynthDef(\pluck, {
					var env, mod, sig;
					env = Env.perc(\atk.kr(0.01), \dec.kr(1), \am.kr(1.0)).kr(2);
					mod = SinOsc.ar(\freq.kr(440) * fR * 2, 0, \mmul.kr(1.0));
					sig = SinOsc.ar(\freq.kr + (mod * 5) * [1, 2, 2 * fR, 4, 1, 1, 1, 1], 0, \mul.kr(1.0)).sum * 0.13;
					sig = sig.blend(SinOsc.ar(\freq.kr + (mod * 5), 0, \mul.kr), 0.95);
					sig = sig.blend(Pulse.ar(\freq.kr * [1, 2, 2 * fR, 4, 1, 1, 1, 1], 0.7, \mul.kr).sum * 0.15, 0.05);
					sig = RLPF.ar(sig, 4000, 0.7);
					sig = sig * env;
					sig = Pan2.ar(sig, \pan.kr(0));
					Out.ar(\out.kr(0), sig);
				}).add;

				SynthDef(\synth, {
					var env, mod, sig;
					env = Env.perc(\atk.kr(0.01), \dec.kr(1), \am.kr(1.0)).kr(2);
					mod = SinOsc.ar(\freq.kr(440) * fR * 2, 0, \mmul.kr(1.0));
					sig = SinOsc.ar(\freq.kr + (mod * 5) * [1, 2, 2 * fR, 4, 1, 1, 1, 1], 0, \mul.kr(1.0)).sum * 0.13;
					sig = sig.blend(SinOsc.ar(\freq.kr + (mod * 5), 0, \mul.kr), 0.95);
					sig = sig.blend(Pulse.ar(\freq.kr * [1, 2, 2 * fR, 4, 1, 1, 1, 1], 0.7, \mul.kr).sum * 0.15, 0.05);
					sig = sig.blend(Blip.ar(\freq.kr, 20, \mul.kr), 0.3);
					sig = SinOsc.ar(\freq.kr, 0, \mul.kr).blend(sig, 0.35);
					sig = RLPF.ar(sig, 3000, 0.9);
					sig = RHPF.ar(sig, 500, 0.8);
					sig = sig * env;
					sig = Pan2.ar(sig, \pan.kr(0));
					Out.ar(\out.kr(0), sig);
				}).add;

				SynthDef(\synth2, {
					var env, mod, sig;
					env = Env.perc(\atk.kr(0.01), \dec.kr(1), \am.kr(1.0)).kr(2);
					mod = SinOsc.ar(\freq.kr(440) * fR * 2, 0, \mmul.kr(1.0));
					sig = LFTri.ar(\freq.kr, 0, \mul.kr(1.0));
					sig = sig.blend(Blip.ar(\freq.kr, 20, \mul.kr), 0.3);
					sig = RLPF.ar(sig, 2000, 0.95);
					sig = RHPF.ar(sig, 800, 0.8);
					sig = SinOsc.ar(\freq.kr, 0, \mul.kr).blend(sig, 0.4);
					sig = RLPF.ar(sig, SinOsc.kr(0.13, 0.5, 3500).abs + 400, 0.7);
					sig = MojiDistort2.ar(sig, 0.5, 0.1, 0.03, 0, 0, 0);
					sig = sig * env;
					sig = Pan2.ar(sig, \pan.kr(0));
					Out.ar(\out.kr(0), sig);
				}).add;

				Ndef(\arp, {
					var sig, mod, freq;
					freq = Demand.kr(Impulse.kr(tempo * 8), 0, Dseq([Dseq([chords[0][0], chords[0][2], scale.choose, chords[0][1]], 4), Dseq([chords[1][0], chords[1][2], scale.choose, chords[1][1]], 4), Dseq([chords[2][0], chords[2][2], scale.choose, chords[2][1]], 4), Dseq([chords[3][0], chords[3][2], scale.choose, chords[3][1]], 4)], inf) * Drand([1, 2, 2, 2, 2, 4, 4, 2, 2, 2, 4, 1, 0.5], inf));
					mod = SinOsc.ar(freq * fR, 0, 1.0);
					sig = SinOsc.ar(freq + (mod * 50), 0, 1.0);
					sig = sig.blend(Saw.ar(freq, 1.0), 0.4);
					sig = RLPF.ar(sig, freq * 0.8 + (LFNoise2.kr(0.2, 1300).abs), 0.5 + LFNoise2.kr(0.3, 0.4).abs);
					sig = Pan2.ar(sig, LFNoise2.kr(0.08, 0.5));
					sig = sig * 0.13 * LFNoise2.kr(0.02 + SinOsc.kr(0.05, 0, 0.12).abs, 0.9).abs * 0.95;
					sig = HPF.ar(sig, 1000).blend(sig, 0.6);

					sig = FreeVerb.ar(sig, 0.3, 0.75, 0.1);
					sig = MojiDistort2.ar(sig, 0.03, 0.03, 0.01);
					sig = MojiCompressor.ar(sig * 0.8, 0.3, 0.85, 1, 0.001, 0.001) * 0.2;
					SendReply.ar(Impulse.ar(8.5), '/arp', sig);
					sig = sig * 0.8;
					sig = sig * 0.6;
					sig = Limiter.ar(sig, 0.1) * 1.25;

				});

				Ndef(\arp2, {
					var sig, mod, freq;
					freq = Demand.kr(Impulse.kr(tempo * [4, 8].choose), 0, Dseq([Dseq([chords[0][0], chords[0][2], scale.choose, chords[0][1]], 4), Dseq([chords[1][0], chords[1][2], scale.choose, chords[1][1]], 4), Dseq([chords[2][0], chords[2][2], scale.choose, chords[2][1]], 4), Dseq([chords[3][0], chords[3][2], scale.choose, chords[3][1]], 4)], inf) * Drand([1, 2, 2, 2, 2, 4, 4, 2, 2, 2, 4, 1, 0.5], inf)) * 2;
					mod = SinOsc.ar(freq * fR, 0, 1.0);
					sig = SinOsc.ar(freq + (mod * 50), 0, 1.0);
					sig = sig.blend(Saw.ar(freq, 1.0), 0.4);
					sig = RLPF.ar(sig, freq * 0.8 + (LFNoise2.kr(0.25, 900).abs), 0.5 + LFNoise2.kr(0.3, 0.4).abs);
					sig = Pan2.ar(sig, LFNoise2.kr(0.08, 0.5));
					sig = sig * 0.13 * LFNoise2.kr(0.08 + SinOsc.kr(0.035, 0, 0.12).abs, 0.9).abs * 0.78;

					sig = FreeVerb.ar(sig, 0.3, 0.75, 0.1);
					sig = MojiDistort2.ar(sig, 0.03, 0.03, 0.01) * 1.2;
					sig = MojiCompressor.ar(sig * 0.8, 0.5, 0.85, 2, 0.001, 0.001) * 0.17;
					sig = HPF.ar(sig, 1000).blend(sig, 0.6);
					SendReply.ar(Impulse.ar(8.5), '/arp2', sig);
					sig = sig * 0.8;
					sig = sig * 0.6;
					sig = Limiter.ar(sig, 0.1) * 1.25;


				});

				Ndef(\d, {
					var sig, freq;
					freq = [scale[0], scale[2], scale[4], scale[0]] * 2;
					sig = SinOsc.ar(freq, 0, 0.07) * 0.25;
					sig = sig.sum;
					sig = Pan2.ar(sig, 0);
					sig = sig * LFNoise2.kr(0.01 + LFNoise2.kr(0.3, 0.03).abs, 0.8);
				});


				Ndef(\fire, {
					var noise, sig;
					noise = RLPF.ar(PinkNoise.ar(0.1), 530, 0.5);
					noise = RHPF.ar(noise, 100, 0.3);
					sig = noise;
					sig = sig.blend(PinkNoise.ar(0.1), rrand(0.5, 0.8));
					sig = HPF.ar(RLPF.ar(sig, LFNoise2.kr(3.5, 5000).abs + 4000, 0.75 + LFNoise2.kr(4.5, 0.05)) * 2, 300) * EnvGen.kr(Env.perc(0.0001, 0.02 + LFNoise2.kr(4.5, 0.01), 1, -5.5), LFNoise0.kr(27.5 + LFNoise2.kr(2, 8.0), 1.15).abs.floor) * LFNoise0.kr(30.0, 2.8).abs;
					sig = sig.blend(noise, 0.8);
					sig = sig.blend(PinkNoise.ar(0.1), rrand(0.5, 0.8));

					sig = (HPF.ar(RLPF.ar(sig, LFNoise2.kr(3.5, 5000).abs + 4000, 0.75 + LFNoise2.kr(4.5, 0.05)) * 2, 300) * EnvGen.kr(Env.perc(0.0001, 0.02 + LFNoise2.kr(4.5, 0.01), 1, -5.5), LFNoise0.kr(27.5 + LFNoise2.kr(2, 8.0), 1.15).abs.floor) * LFNoise0.kr(30.0, 2.8).abs).blend(sig, 0.2);


					sig = sig.blend(noise, 0.895);
					sig = sig.blend(BPF.ar(sig, 280, 0.04), 0.225);
					sig = Pan2.ar(sig, 0.0) * 0.9 * LFNoise2.kr(0.03, 0.95).abs;
				});



				Pdef(\bass, Pbind(
					\instrument, \bass,
					\dur, tSig,
					\dec, tSig * 1.3 * tMul,
					\atk, 0.3,
					\freq, Pseq([chords[0][0], chords[1][0], chords[2][0], chords[3][0]], inf) * 0.5,
					\mul, 0.136,
					\pan, Pwhite(-0.1, 0.1, inf),
					\out, ~bus1
				));

				Pdef(\pluck, Pbind(
					\instrument, Pseq(pluckArray, inf),
					\dur, [0.25, 0.5, 1, 2].choose,
					\mmul, 0.1,
					\dec, 5.5 * tMul,
					\freq, Pseq(pluckMelody, inf) * Prand([1, 2, 1, 2, 2, 4, 2, 4], inf) * 2,
					\mul, 0.135 * 0.7,
					\pan, 0.2,
					\out, ~bus2
				));


				Pdef(\pluck2, Pbind(
					\instrument, Pseq(pluck2Array, inf),
					\dur, [0.125, 0.25, 0.5, 1, 2].choose,
					\mmul, 0.1,
					\dec, 3.5 * tMul,
					\atk, 3.5 * tMul,
					\freq, Pseq(pluck2Melody, inf) * Prand([1, 2, 1, 2, 2, 0.5, 2, 4], inf),
					\mul, 0.02* 0.78,
					\pan, -0.4,
					\out, ~bus1
				));

				Pdef(\synth2, Pbind(
					\instrument, Pseq(synth2Array, inf),
					\dur, [0.25, 0.5, 1, 2].choose,
					\mmul, 0.1,
					\dec, 3.5 * tMul,
					\atk, 3.5 * tMul,
					\freq, Pseq(synth2Melody, inf) * Prand([1, 2, 1, 2, 2, 0.5, 2, 4], inf),
					\mul, 0.02 * 0.78,
					\pan, -0.4,
					\out, ~bus1
				));

				Pdef(\synth, Pbind(
					\instrument, Pseq(synthArray, inf),
					\dur, [0.25, 0.5, 1, 2].choose,
					\mmul, 0.1,
					\dec, 4.5 * tMul,
					\atk, 0.5 * tMul,
					\freq, Pseq(synthMelody, inf) * Prand([1, 2, 1, 2, 2, 0.5, 2, 4], inf),
					\mul, 0.02 * 0.78,
					\pan, -0.4,
					\out, ~bus2
				));

				Pdef(\synth4, Pbind(
					\instrument, Pseq(synthArray, inf),
					\dur, [0.25, 0.5, 1, 2].choose,
					\mmul, 0.04 * 0.9,
					\dec, 5.5 * tMul,
					\atk, 0.5 * tMul,
					\freq, Pseq(synth2Melody, inf) * Prand([1, 2, 1, 2, 2, 0.5, 2, 4], inf) * 2,
					\mul, 0.018,
					\pan, Pwhite(-0.4, 0.5, inf),
					\out, ~bus3
				));

				Pdef(\synth5, Pbind(
					\instrument, Pseq(pluck2Array, inf),
					\dur, [0.25, 0.5, 1, 2, 0.125, 1, 0.5, 0.25].choose,
					\mmul, 0.04 * 0.9,
					\dec, 5.5 * tMul,
					\atk, 0.5 * tMul,
					\freq, Pseq(pluckMelody, inf) * Prand([1, 2, 1, 2, 2, 0.5, 2, 4], inf) * 2,
					\mul, 0.018,
					\pan, Pwhite(-0.4, 0.5, inf),
					\out, ~bus3
				));

				Pdef(\synth3, Pbind(
					\instrument, Pseq(synth3Array, inf),
					\dur, [0.25, 0.5, 1, 2].choose,
					\mul, 0.08 * 0.4,
					\dec, 6 * tMul,
					\freq, Pseq(synth3Melody, inf) * Prand([2, 2, 4, 2, 4, 2, 4, 2], inf) * 2,
					\pan, Pwhite(-1.0, 1.0, inf),
					\out, ~bus3
				));

				Pdef(\chords, Pbind(
					\instrument, \synth,
					\dur, tSig,
					\mul, 0.06,
					\mmul, rrand(0.05, 0.35),
					\dec, tSig * 1.3 * tMul,
					\atk, Pwhite(0.07, 0.5, inf),
					\freq, Pseq(chords, inf) * 2,
					\pan, Pwhite(-0.3, 0.3, inf),
					\out, ~main
				));

				Ndef(\visual, {
					var sig;
					sig = [In.ar(0, 2).sum, Ndef(\arp).ar.sum, Ndef(\arp2).ar.sum, Ndef(\fire).ar.sum, Ndef(\d).ar.sum].sum;
					sig = [sig, DelayN.ar(sig, 0.001, 0.001)];
					Out.ar(~visual, sig);
				});

				first = 0;


				Pdef(\bass).stop;
				Pdef(\pluck).stop;
				Pdef(\pluck2).stop;
				Pdef(\synth).stop;
				Pdef(\synth2).stop;
				Pdef(\synth3).stop;
				Pdef(\synth4).stop;
				Pdef(\synth5).stop;
				Pdef(\chords).stop;

				Pdef(\bass).play(clock);
				Pdef(\pluck).play(clock);
				Pdef(\pluck2).play(clock);
				Pdef(\synth).play(clock);
				Pdef(\synth2).play(clock);
				Pdef(\synth3).play(clock);
				Pdef(\synth4).play(clock);
				Pdef(\synth5).play(clock);
				Pdef(\chords).play(clock);


				Ndef(\fire).play;
				Ndef(\fire).fadeTime = 20;
				Ndef(\fire).play;


				Ndef(\arp).play;
				Ndef(\arp).fadeTime = 20;
				Ndef(\arp).free;
				Ndef(\arp).play;

				Ndef(\arp2).play;
				Ndef(\arp2).fadeTime = 20;
				Ndef(\arp2).free;
				Ndef(\arp2).play;

				Ndef(\d).play;
				Ndef(\d).fadeTime = 20;
				Ndef(\d).free;
				Ndef(\d).play;

				Ndef(\visual).play;
				Ndef(\visual).free;
				Ndef(\visual).play;



			};


		};

		SynthDef(\main, {
			var sig;
			sig = In.ar(~main, 2);
			sig = sig * 0.45;
			sig = FreeVerb.ar(sig, 0.65, 0.65, 0.4);
			sig = LPF.ar(sig, 3600).blend(HPF.ar(sig, 3900), 0.499).blend(sig, 0.29);
			sig = LPF.ar(sig, 1900).blend(HPF.ar(sig, 2000), 0.495).blend(sig, 0.325);
			sig = LPF.ar(sig, 900).blend(HPF.ar(sig, 1400), 0.5).blend(sig, 0.775);
			sig = LPF.ar(sig, 200).blend(HPF.ar(sig, 800), 0.495).blend(sig, 0.825);
			sig = LPF.ar(sig, 1600).blend(HPF.ar(sig, 2580), 0.5).blend(sig, 0.275);
			sig = sig * 0.8;
			sig = MojiCompressor.ar(LPF.ar(sig * 0.9, 800), 0.85, 0.455, 4.5, 0.003, 0.003).blend(
				MojiCompressor.ar(HPF.ar(sig, 800), 0.8, 0.2, 5, 0.003, 0.003), 0.5);
			sig = MojiCompressor.ar(sig, 0.2, 0.9, 1, 0.001, 0.001, 0.1);
			sig = sig * 1.125;
			sig = MojiCompressor.ar(sig, 0.2, 0.9, 1, 0.001, 0.001, 0.1);
			sig = MojiDistort2.ar(sig * 0.8, 0.03, 0.01, 0.004, 0.0002, 0, 0, -400);
			sig = LPF.ar(sig, 2300).blend(HPF.ar(sig, 3680), 0.475).blend(sig, 0.65);
			sig = sig * 1.3;
			sig = MojiDistort2.ar(sig, 0.1, 0.01, 0.01, 0.01, 0.01, 0.01);
			sig = sig.blend(LPF.ar(sig, 1800), 0.22) * 1.08;
			sig = HPF.ar(sig, 60);
			sig = HPF.ar(sig, 40);
			sig = HPF.ar(sig, 40);
			sig = sig * 1.2;

			sig = Limiter.ar(sig * 1.7, 0.9);
			SendReply.ar(Impulse.ar(8.5), '/main', sig);
			Out.ar(0, sig);
		}).add;

		SynthDef(\bus1, {
			var sig;
			sig = In.ar(~bus1, 2);
			sig = FreeVerb.ar(sig, 0.45, 0.95, 0.2) * LFNoise2.kr(0.05, 1.0).abs;
			Out.ar(~main, sig);
		}).add;

		SynthDef(\bus2, {
			var sig;
			sig = In.ar(~bus2, 2);
			sig = FreeVerb.ar(sig, 0.6, 0.75, 0.2) * LFNoise2.kr(0.02, 1.0).abs;
			Out.ar(~main, sig);
		}).add;

		SynthDef(\bus3, {
			var sig;
			sig = In.ar(~bus3, 2);
			sig = FreeVerb.ar(sig, 0.75, 0.75, 0.2) * LFNoise2.kr(0.3, 1.0).abs;
			Out.ar(~main, sig);
		}).add;



		Synth(\main);


		Synth(\bus1);
		Synth(\bus2);
		Synth(\bus3);

		OSCdef(\main, {
			arg sig;
			~aC = (sig[3].abs * 80).clip2(1.0);
		}, '/main');

		OSCdef(\arp, {
			arg sig;
			~bC = (sig[3].abs * 50).clip2(1.0);
		}, '/arp');

		OSCdef(\arp2, {
			arg sig;
			~aC = (sig[3].abs * 50).clip2(1.0);
		}, '/arp2');






		Tdef(\task1, {
			gen.();
			wait([tSig * 2, tSig * 2, tSig * 4, tSig * 8, tSig * 8, tSig * 4, tSig * 16, tSig * 8, tSig * 8].choose);
			Tdef(\task2).stop;
			Tdef(\task2).play(clock);
		});

		Tdef(\task2, {
			gen.();
			wait([tSig * 2, tSig * 2, tSig * 4, tSig * 8, tSig * 8, tSig * 8, tSig * 8].choose);
			Tdef(\task1).stop;
			Tdef(\task1).play(clock);
		});

		Tdef(\task2).play(clock);

		Task({



			loop{

				scope.scopeView.waveColors_([Color(~aC, ~bC, ~cC)]);

				wait(0.4);
			};
		}).play(AppClock);



		scope = Server.local.scope;
		scope.bus_(~visual);

	}

}



Livestream42_2 : Livestream {

	*play {
		var tuning, scale, tSig, clock, time, drumArray, kickArray, snareArray, snareNum, snare2Num, snare2Array, kickNum, index, drumDur, hatArray, genLoop, drumBool, acidBool, lead2Bool, melody, chords, fRatio, tRatio, padBool, kickBool, snareBool, snare2Bool, hatBool, tempBool, scaleBool, pluckBool, scope, percArray, percNum, percBool, bassBool, repattern, acidR, first, chordBool, tSigBool, cD;


		~visual = Bus.audio(Server.local, 2);
		~reverb = Bus.audio(Server.local, 2);
		~distortion = Bus.audio(Server.local, 2);
		~main = Bus.audio(Server.local, 2);


		scope = Server.local.scope;
		scope.bus_(~visual);


		~aC = 0.5;
		~bC = 0.5;
		~cC = 0.5;
		first = 1;


		genLoop = {


			scaleBool = rrand(-8, 2);
			if((scaleBool >= 1) || (first >= 1)){
				~tuning = TuningArray.edo(rrand(45.5, 52.8), 38);
				tuning = ~tuning;
				~scale = [tuning[0], tuning[6], tuning[11], tuning[16], tuning[21], tuning[[22, 25, 25, 28, 28, 28, 28, 23, 25, 28].choose], tuning[33]];
				scale = ~scale;
			};
			tuning = ~tuning;
			scale = ~scale;
			fRatio = scale[4]/scale[0];
			tRatio = scale[2]/scale[0];

			tempBool = rrand(-8, 2);
			if((tempBool >= 1)|| (first >= 1)){

				~time = rrand(60.0, 125.0)/60;
				time = ~time;
				~clock = TempoClock(time);
				clock = ~clock;
			};
			tSigBool = rrand(-9, 2);
			if((tSigBool >= 1) || (first >= 1)){
				~tSig = rrand(3, 13);
				tSig = ~tSig;
			};
			tSig = ~tSig;
			time = ~time;
			clock = TempoClock(time);
			drumArray = Array.fill(tSig * [4, 8, 16].choose, {rrand(0, 4)});
			hatArray = Array.fill(drumArray.size, {rrand(0, 1)});
			kickNum = drumArray[0];
			if(kickNum == 0){
				snareNum = 1;
			}{
				snareNum = 0;
			};

			snare2Num = 2;
			if(kickNum == 2){
				snare2Num = 1;
			};
			percNum = 3;
			if(kickNum == 3){
				percNum = 1;
			};

			drumBool = rrand(-2, 9);
			acidBool = rrand(-2, 3);
			lead2Bool = rrand(-2, 3);
			padBool = rrand(-2, 3);
			kickBool = rrand(-1, 4);
			snareBool = rrand(-1, 4);
			snare2Bool = rrand(-1, 4);
			hatBool = rrand(-1, 4);
			pluckBool = rrand(-2, 3);
			percBool = rrand(-2, 3);
			bassBool = rrand(-1, 3);
			repattern = rrand(-5, 3);
			chordBool = rrand(-3, 4);

			if(bassBool >= 1){
				acidR = 2;
				if(repattern <= 0){
					(Ndef(\acid, {
						var env, freq, sig, fb;
						env = Impulse.kr(time * [2, 4, 8, 4, 4, 4, 1].choose);
						env = EnvGen.kr(Env.perc(0.01, 0.25 + LFNoise2.kr(rrand(0.05, 1.5), 4.5).abs), env);
						freq = Impulse.kr(time * [2, 4, 8, 4, 4, 4].choose) * LFNoise2.kr(20.3, 7.15).abs.floor;
						freq = Demand.kr(freq, 0, Dseq(Array.fill(melody, {scale[rrand(0, 6)] * [0.25, 0.5, 1, 2].choose}), inf)) * 0.5 * acidR;
						sig = SinOsc.ar(freq, 0, 0.4);
						sig = sig.blend(Saw.ar(freq, 0.4), rrand(0.0, 1.0)) * 0.8;
						sig = sig.blend(Pulse.ar(freq, 0.5, 0.4), rrand(0.0, 0.8)) * 0.7;
						fb = DelayN.ar(sig, 0.0002, 0.0002);
						sig = sig * (1 + (fb * rrand(0.0, 1.25))) * 0.8;
						sig = sig * 0.7;
						sig = MojiDistort2.ar(sig, 0.4, 0.1, 0.2, 0.1, 0.1, 0.1);
						sig = RLPF.ar(sig, 50 + LFNoise2.kr(rrand(0.1, 0.5), 7000).abs, 0.2 + LFNoise2.kr(rrand(0.05, 0.45), 0.8).abs);
						sig = SinOsc.ar(freq, 0, 0.4).blend(sig, rrand(0.0, 1.0));
						sig = sig.blend(Saw.ar(freq, 0.4), rrand(0.0, 1.0)) * 0.8;
						sig = sig.blend(Pulse.ar(freq, 0.5, 0.4), rrand(0.0, 0.8)) * 0.7;
						sig = RLPF.ar(sig, 50 + LFNoise2.kr(rrand(0.1, 0.5), 7000).abs, 0.2 + LFNoise2.kr(rrand(0.05, 0.45), 0.8).abs);
						sig = sig * rrand(0.95, 0.6);
						sig = sig * (1 + (fb * rrand(0.0, 1.25))) * 0.8;
						sig = MojiDistort2.ar(sig, 0.4, 0.1, 0.2, 0.1, 0.1, 0.1) * 0.85;
						sig = sig * env * rrand(0.6, 1.05);
						sig = sig.softclip;
						sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.5, 0.9));
						sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.35, 0.8));

						sig = Pan2.ar(sig, LFNoise2.kr(rrand(0.15, 0.7), 0.3));
						sig = sig * 0.7;
						sig = sig * 0.45;
						sig = sig * 0.8 * 0.5;
						sig = MojiCompressor.ar(sig * 0.9, 0.55, 0.365, 1.25, 0.01, 0.01, 0.2);
						sig = Limiter.ar(sig, 0.4);
						SendReply.ar(Impulse.ar(0.3), '/acid', sig);
						sig;
					}));
				};
			}{
				acidR = 1;
			};


			index = 0;
			kickArray = Array.fill(drumArray.size, {
				var sym;
				if((drumArray[index] == kickNum) || (drumArray[index] == 4)){
					sym = \kick;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});

			index = 0;
			snareArray = Array.fill(drumArray.size, {
				var sym;
				if(drumArray[index] == snareNum){
					sym = \snare;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});

			index = 0;
			snare2Array = Array.fill(drumArray.size, {
				var sym;
				if(drumArray[index] == snare2Num){
					sym = \snare2;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});

			index = 0;
			hatArray = Array.fill(hatArray.size, {
				var sym;
				if(hatArray[index] == 1){
					sym = \hat;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});

			index = 0;
			percArray = Array.fill(drumArray.size, {
				var sym;
				if(drumArray[index] == percNum){
					sym = \perc;
				}{
					sym = \rest;
				};
				index = index + 1;
				sym;
			});




			melody = tSig * [1, 2, 4, 8].choose;

			chords = [[[scale[0], scale[2], scale[4]], [scale[0], scale[2], scale[4]], [scale[0], scale[2], scale[4]], [scale[0], scale[2], scale[4]]],
				[[scale[2], scale[4], scale[6]], [scale[2], scale[4], scale[6]], [scale[2], scale[4], scale[6]], [scale[2], scale[4], scale[6]]],
				[[scale[0], scale[2], scale[4]], [scale[4], scale[6], scale[1] * 2], [scale[3], scale[5], scale[0] * 2], [scale[2], scale[4], scale[6]]],
				[[scale[1], scale[3], scale[5]], [scale[4], scale[6], scale[1] * 2], [scale[0], scale[2], scale[4]], [scale[0], scale[2], scale[4]]],
				[[scale[2], scale[4], scale[6]], [scale[4], scale[6], scale[1] * 2], [scale[3], scale[5], scale[0] * 2], [scale[0], scale[2], scale[4]]]].choose;


			if((repattern >= 1) || (first >= 1)){





				SynthDef.new(\bass, {
					var env, sig;
					env = Env.perc(\atk.kr(0.01), \dec.kr(2.0), \am.kr(1.0)).kr(2);
					sig = Pulse.ar(\freq.kr(440), 0.5, \mul.kr(1.0));
					sig = SinOsc.ar(\freq.kr, 0, \mul.kr).blend(sig, 0.4);
					sig = RLPF.ar(sig, 840 + (env * 2000), 0.85);
					sig = sig * env;
					sig = Pan2.ar(sig, \pan.kr(0));
					SendReply.ar(Impulse.ar(0.3), '/acid', sig);
					Out.ar(\out.kr(0), sig);
				}).add;




				(Ndef(\reverb, {
					var sig;
					sig = In.ar(~reverb, 2);
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 350), 1500), 1.0, 0.6, 0.3).blend(sig, rrand(0.1, 0.6));
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 350), 1500), 1.0, 0.6, 0.3).blend(sig, rrand(0.1, 0.6)) * 1.25;
					sig = sig * 0.8 * 0.5;
					sig = MojiCompressor.ar(sig * 0.9, 0.55, 0.165, 1.25, 0.01, 0.01, 1.2);
					sig = Limiter.ar(sig, 0.8);
					sig;
				}));

				Ndef(\reverb).fadeTime = 3.5;

				(Ndef(\distortion, {
					var sig;
					sig = In.ar(~distortion, 2);
					sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.1, 0.2, 0.1, 0.3);
					sig = MojiDistort2.ar(sig, 0.8, 0.1, 0.1, 0.2, 0.1, 0.3);
					sig = MojiDistort2.ar(sig, 0.3, 0.3, 0.1, 0.2, 0.1, 0.3);
					sig = MojiDistort2.ar(sig, 0.1, 0.01, 0.01, 0.01, 0.01, 0.01) * 0.6;
					sig = sig * 0.8 * 0.5;
					sig = MojiCompressor.ar(sig * 0.9, 0.55, 0.165, 1.25, 0.01, 0.01, 1.2);
					sig = Limiter.ar(sig, 0.8);
					sig;
				}));

				(SynthDef(\pad, {
					var env, sig, mod;
					env = Env.perc(\atk.kr(2.5), \dec.kr(2.0), \am.kr(1.0), [3.0, 2.0]).kr(2);
					mod = SinOsc.ar(\freq.kr(440) * fRatio * 2, 0, \mmul.kr(1.0));
					sig = SinOsc.ar(\freq.kr + (mod * 250) , (0 + (mod * 0.2 * env)).clip2(0.99), \mul.kr(1.0)) * 0.8;
					sig = sig.blend(Saw.ar(\freq.kr, \mul.kr), 0.1);
					sig = Pan2.ar(sig * env, \pan.kr(0.0));
					sig = sig * 0.5;
					sig = sig * 0.45;
					SendReply.ar(Impulse.ar(0.3), '/lead', sig);
					Out.ar(\out.kr(0), sig);
				}).add;
				);

				(SynthDef(\kick, {
					var env, sig;
					env = Env.perc(0.01, 0.38, \am.kr(1.0), -5.5).kr(2);
					sig = SinOsc.ar(0.3 + (env * 100), 0, \mul.kr(1.0));sig = sig * 0.5;
					sig = sig * env * 1.1;
					sig = ((sig * 2).floor * 0.5).blend(sig, 0.975 + rrand(0.0, 0.025));
					sig = MojiDistort2.ar(sig, 0.35, 0.2, 3);
					sig = MojiCompressor.ar(sig, 0.5, 0.7, 1.5, 0.05, 0.03, 1.35);
					sig = MojiDistort2.ar(sig, 0.3, 0.01, 0.01, 0.02, 0.1, 0.1);
					sig = Pan2.ar(sig, \pan.kr(0));
					sig = MojiDistort2.ar(sig, 0.4, 0.03, 0.08, 0.1);
					sig = MojiDistort2.ar(sig, 0.3, 0.03, 0.08, 0.15, 0.5, 1);
					sig = ((sig * 3).floor * 0.25).blend(sig, (0.975 + rrand(0.0, 0.025) * 1.4).clip2(1.0));
					sig = sig * env * 0.8;
					sig = MojiDistort2.ar(sig, 0.9, 0.02, 0.02, 0.02, 0.02, 1);
					sig = RLPF.ar(sig, 2000 + (env * 1500), 0.5 + (env * 0.4));
					sig = MojiDistort2.ar(sig, 0.8, 0.29, 0.25, 0.25, 0.8, 2.5) * 3;
					sig = Limiter.ar(sig, 1.0) * 0.725;
					sig = sig * 0.5;
					sig = sig * 0.685;
					sig = sig * 0.45 * 1.5;
					SendReply.ar(Impulse.ar(0.3), '/lead2', sig);
					Out.ar(\out.kr(0), sig * 0.1);
					Out.ar(0, sig * 0.9);
				}).add;
				);


				(SynthDef(\snare, {
					var env, sig;
					env = Env.perc(0.01, 0.05, \am.kr(1.0), -5).kr;
					sig = SinOsc.ar(scale[0] * 4 + (env * 350) + WhiteNoise.ar(rrand(0.0, 800.0) + (rrand(0.0, 1500.0) * env)), 0, \mul.kr(1.0));
					sig = sig.blend(PinkNoise.ar.blend(WhiteNoise.ar, rrand(0.0, 1.0)), rrand(0.0, 0.065));
					sig = HPF.ar(sig, 300);
					sig = LPF.ar(sig, 7800);
					env = Env.perc(0.01, 0.25, \am.kr(1.0), -7.0).kr(2);
					sig = sig * env * rrand(0.6, 0.8);

					sig = MojiDistort2.ar(sig, rrand(0.1, 0.35), 0.2, 3);
					sig = MojiCompressor.ar(sig, 0.8, 0.65, 3.9, 0.02, 0.04, 1.35);
					sig = MojiDistort2.ar(sig, rrand(0.05, 0.3), 0.01, 0.01, 0.05, 0.1, 0.1);
					sig = sig * 0.17;
					sig = Pan2.ar(sig, \pan.kr(0));
					sig = MojiDistort3.ar(sig, 0.3, 0.03, 0.08, 0.1);
					sig = MojiDistort3.ar(sig, 0.1, 0.03, 0.08, 0.1, 0.5, 1);

					sig = sig * 0.5;
					sig = sig * 0.5;
					sig = sig * 0.45 * 1.5;
					SendReply.ar(Impulse.ar(0.3), '/lead', sig);
					Out.ar(\out.kr(0), sig) * 0.5;
					Out.ar(~reverb, sig * 0.15);
				}).add;
				);


				(SynthDef(\snare2, {
					var env, sig, in, fb;
					in = LocalIn.ar;
					env = Env.perc(0.01, 0.05, \am.kr(1.0), -5).kr;
					sig = SinOsc.ar(scale[0] * 5 + (env * 150) + (in * 10000 * env * 2), 0, \mul.kr(1.0));

					env = Env.perc(0.01, 0.4, \am.kr(1.0), -7.0).kr(2);
					fb = DelayN.ar(sig, 0.001, 0.001);
					sig = sig * (1 + (fb * 3.5));
					fb = DelayN.ar(sig, 0.001, 0.001);
					sig = sig * (1 + (fb * 100));
					sig = MojiDistort3.ar(sig, 0.5, 0.83, 3.88, 2.55, 3.85, 2.0, 1);
					fb = DelayN.ar(sig, 0.001, 0.001);
					sig = sig * (1 + (fb * 100));
					sig = MojiDistort2.ar(sig, 0.5, 1.83, 3.88, 5.55, 0.85, 8.0, 1);
					fb = DelayN.ar(sig, 0.001, 0.001);
					sig = sig.blend(LPF.ar(HPF.ar(WhiteNoise.ar, 2500), 10000), 0.1);
					sig = sig * (1 + (fb * 100));
					sig = MojiDistort2.ar(sig, 0.5, 0.83, 3.88, 2.55, 3.85, 2.0, 1);
					env = Env.perc(0.01, 0.05, \am.kr(1.0), -5).kr;
					sig = SinOsc.ar(scale[0] * [2, 3, 4, 5].choose + (env * 150) + (in * 6000) + (sig * 10000), 0, \mul.kr(1.0));
					fb = DelayN.ar(sig, 0.001, 0.001);
					sig = sig * (1 + (fb * 3.5));
					sig = MojiDistort2.ar(sig, 0.8, 0.81, 0.01, 0.25, 0.3, 0.2);
					sig = sig * (1 + (fb * 3.5));
					sig = MojiDistort2.ar(sig, 0.8, 0.2, 0.48, 0.1);
					sig = MojiDistort2.ar(sig, 0.8, 0.03, 0.88, 0.5, 0.5, 2.0, 1);
					sig = MojiCompressor.ar(sig, 0.4, 0.75, 1.9, 0.05, 0.04, 1.5);
					sig = MojiDistort2.ar(sig, 0.1, 0.01, 0.01, 0.01, 0.01, 0.01);


					env = Env.perc(0.01, 0.2, \am.kr(1.0), -7.0).kr(2);
					sig = sig * env * 1.95;
					LocalOut.ar(sig);
					sig = Pan2.ar(sig, \pan.kr(0));
					sig = sig * 0.5;
					sig = sig * 0.5;
					sig = sig * 0.45 * 1.5;
					Out.ar(\out.kr(0), sig);
				}).add;
				);

				(SynthDef.new(\hat, {
					var env, sig;
					env = Env.perc(\atk.kr(0.01), \dec.kr(0.05), \am.kr(1.0)).kr(2);
					sig = Pulse.ar([scale[0], scale[0] + 0.35] * 4, 0.5, \mul.kr(1.0)).sum * 0.5;
					sig = SinOsc.ar(scale[0] * 8 * [1, 8, 14.8, 7.5, 7.75, 8.3, 8.33, 9, 10, 10.5, 10.05, 10.2, 13, 13.5, 12, 12.2, 12.3, 12.8, 11, 11.1], 0, \mul.kr(1.0)).sum * 0.1;
					sig = sig * env;
					sig = HPF.ar(sig, 2000);
					sig = sig.blend(HPF.ar(WhiteNoise.ar, 1500) * env, 0.06);
					sig = Pan2.ar(sig, \pan.kr(0.0)) * 0.7;
					sig = sig * 0.5;
					sig = sig * 0.5;
					sig = sig * 0.45 * 1.75;
					Out.ar(\out.kr(0), sig);
				}).add;
				);

				(SynthDef.new(\perc, {
					var env, sig;
					env = Env.perc(\atk.kr(0.01), \dec.kr(0.05), \am.kr(1.0)).kr(2);
					sig = SinOsc.ar(scale[4] * 8 + (env * 100) + (fRatio * 500) + (tRatio + 500), 0, \mmul.kr(1.0));
					sig = SinOsc.ar(scale[4] * 2 + (sig * 5000) + (env * 100), 0, \mul.kr(1.0));
					sig = sig * env;
					sig = LPF.ar(sig, 1000);
					sig = Pan2.ar(sig, \pan.kr(0.0)) * 0.4;
					sig = sig * 0.5;
					sig = sig * 0.35;
					sig = sig * 0.45 * 1.5;
					Out.ar(\out.kr(0), sig);
				}).add;
				);


				(SynthDef(\pluck, {
					var env, sig, mod, freq;
					env = Env.perc(\atk.kr(0.01), \dec.kr(0.5) + LFNoise2.kr(0.01, 0.9).abs, \am.kr(1.0)).kr(2);
					freq = \freq.kr(440);
					mod = SinOsc.ar(freq * [tRatio, fRatio].choose, 0, \mmul.kr(1.0));
					freq = freq + (mod * 2);
					sig = SinOsc.ar(freq + (mod * 400), 0, \mul.kr(1.0));
					sig = sig.blend(Saw.ar(freq, \mul.kr), 0.2);
					sig = sig * env;
					sig = Pan2.ar(sig, \pan.kr(0.0));
					sig = sig * 0.5;
					sig = sig * 0.85;
					sig = sig * 0.45;
					SendReply.ar(Impulse.ar(0.3), '/lead2', sig);
					Out.ar(\out.kr(0), sig);
				}).add;
				);


				(Ndef(\acid, {
					var env, freq, sig, fb;
					env = Impulse.kr(time * [2, 4, 8, 4, 4, 4, 1].choose);
					env = EnvGen.kr(Env.perc(0.01, 0.25 + LFNoise2.kr(rrand(0.05, 1.5), 4.5).abs), env);
					freq = Impulse.kr(time * [2, 4, 8, 4, 4, 4].choose) * LFNoise2.kr(20.3, 7.15).abs.floor;
					freq = Demand.kr(freq, 0, Dseq(Array.fill(melody, {scale[rrand(0, 6)] * [0.25, 0.5, 1, 2].choose}), inf)) * 0.5 * acidR;
					sig = SinOsc.ar(freq, 0, 0.4);
					sig = sig.blend(Saw.ar(freq, 0.4), rrand(0.0, 1.0)) * 0.8;
					sig = sig.blend(Pulse.ar(freq, 0.5, 0.4), rrand(0.0, 0.8)) * 0.7;
					fb = DelayN.ar(sig, 0.0002, 0.0002);
					sig = sig * (1 + (fb * rrand(0.0, 1.25))) * 0.8;
					sig = sig * 0.7;
					sig = MojiDistort2.ar(sig, 0.4, 0.1, 0.2, 0.1, 0.1, 0.1);
					sig = RLPF.ar(sig, 50 + LFNoise2.kr(rrand(0.1, 0.5), 7000).abs, 0.2 + LFNoise2.kr(rrand(0.05, 0.45), 0.8).abs);
					sig = SinOsc.ar(freq, 0, 0.4).blend(sig, rrand(0.0, 1.0));
					sig = sig.blend(Saw.ar(freq, 0.4), rrand(0.0, 1.0)) * 0.8;
					sig = sig.blend(Pulse.ar(freq, 0.5, 0.4), rrand(0.0, 0.8)) * 0.7;
					sig = RLPF.ar(sig, 50 + LFNoise2.kr(rrand(0.1, 0.5), 7000).abs, 0.2 + LFNoise2.kr(rrand(0.05, 0.45), 0.8).abs);
					sig = sig * (1 + (fb * rrand(0.0, 1.25))) * 0.8;
					sig = sig * rrand(0.95, 0.6);
					sig = MojiDistort2.ar(sig, 0.4, 0.1, 0.2, 0.1, 0.1, 0.1) * 0.85;
					sig = sig * env * rrand(0.6, 1.05);
					sig = sig.softclip;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.5, 0.9));
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.35, 0.8));
					sig = Pan2.ar(sig, LFNoise2.kr(rrand(0.15, 0.7), 0.3));
					sig = sig * 0.7;
					sig = sig * 0.45;
					sig = sig * 0.8 * 0.5;
					sig = MojiCompressor.ar(sig * 0.9, 0.55, 0.365, 1.25, 0.01, 0.01, 0.2);
					sig = Limiter.ar(sig, 0.4);
					SendReply.ar(Impulse.ar(0.3), '/acid', sig);
					sig;
				}));

				(Ndef(\lead, {
					var env, freq, sig, fb;
					env = Impulse.kr(time * [2, 4, 1, 2, 1, 0.5, 0.25, 1, 1, 2, 1, 1, 1, 0.5, 0.25, 1, 1, 2, 1, 1, 1, 0.5, 0.25, 1, 1].choose) * LFNoise2.kr(18.3, 6.15).abs.floor;
					env = EnvGen.kr(Env.perc(0.01, 0.5 + LFNoise2.kr(rrand(0.05, 1.5), 1.05).abs), env);
					freq = Impulse.kr(time * [2, 4, 4, 2, 1, 0.5, 0.25, 12, 4, 8, 4, 4, 4].choose) * LFNoise2.kr(3.3, 5.15).abs.floor;
					freq = Demand.kr(freq, 0, Dseq(Array.fill(melody, {scale[rrand(0, 6)] * [4, 0.5, 1, 2].choose}), inf) * Drand([0.5, 1], inf)) * 2;
					sig = SinOsc.ar(freq, 0, 0.4);
					fb = DelayN.ar(sig, 0.0002, 0.0002);
					sig = sig * (1 + (fb * rrand(0.0, 0.5)));
					sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.2, 0.1, 0.1, 0.1);
					sig = sig * (1 + (fb * rrand(0.0, 0.5)));
					sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.2, 0.1, 0.1, 0.1) * 0.6;
					sig = sig * env;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.15, 0.9));
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.25, 0.9));
					sig = Pan2.ar(sig, LFNoise2.kr(rrand(0.15, 0.7), 0.3)) * 0.5;
					sig = sig * 0.5;
					sig = sig * 0.85;
					sig = sig * 0.45;
					sig = sig * 0.8 * 0.5;
					sig = MojiCompressor.ar(sig * 0.9, 0.55, 0.365, 1.25, 0.01, 0.01, 0.2);
					sig = Limiter.ar(sig, 0.4);
					SendReply.ar(Impulse.ar(0.3), '/lead', sig);

					sig;
				}));

				(Ndef(\lead2, {
					var env, freq, sig, fb;
					env = Impulse.kr(time * [2, 4, 1, 2, 1, 0.5, 0.25, 1, 1, 2, 1, 1, 1, 0.5, 0.25, 1, 1, 2, 1, 1, 1, 0.5, 0.25, 1, 1].choose) * LFNoise2.kr(18.3, 6.15).abs.floor;
					env = EnvGen.kr(Env.perc(0.01, 0.5 + LFNoise2.kr(rrand(0.05, 1.5), 1.05).abs), env);
					freq = Impulse.kr(time * [2, 4, 4, 2, 1, 0.5, 0.25, 12, 4, 8, 4, 4, 4].choose) * LFNoise2.kr(3.3, 5.15).abs.floor;
					freq = Demand.kr(freq, 0, Dseq(Array.fill(melody, {scale[rrand(0, 6)] * [4, 0.5, 1, 2].choose}), inf) * Drand([0.5, 1], inf)) * 2;
					sig = SinOsc.ar(freq, 0, 0.4);
					fb = DelayN.ar(sig, 0.0002, 0.0002);
					sig = sig * (1 + (fb * rrand(0.0, 0.5)));
					sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.2, 0.1, 0.1, 0.1);
					sig = sig * (1 + (fb * rrand(0.0, 0.5)));
					sig = MojiDistort2.ar(sig, 0.2, 0.1, 0.2, 0.1, 0.1, 0.1) * 0.6;
					sig = sig * env;
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.15, 0.9));
					sig = FreeVerb.ar(LPF.ar(HPF.ar(sig, 500), 2000), 1.0, 0.4, 0.3).blend(sig, rrand(0.25, 0.9));
					sig = Pan2.ar(sig, LFNoise2.kr(rrand(0.15, 0.7), 0.3)) * 0.5;
					sig = sig * 0.5;
					sig = sig * 0.85;
					sig = sig * 0.45;
					sig = sig * 0.8 * 0.5;
					sig = MojiCompressor.ar(sig * 0.9, 0.55, 0.365, 1.25, 0.01, 0.01, 0.2);
					sig = Limiter.ar(sig, 0.4);
					SendReply.ar(Impulse.ar(0.3), '/lead2', sig);
					sig;
				}));



				drumDur = [0.25, 0.5].choose;

				Pdef(\kick, Pbind(
					\instrument, Pseq(kickArray, inf),
					\dur, drumDur,
					\mul, 0.8 * 1.15,
					\out, [Pseq([~main, ~main, ~main, ~reverb, ~main, ~main, ~distortion, ~main, ~main, ~reverb, ~distortion, ~main, ~main, ~distortion, ~main, ~reverb], inf), Pseq([~main, ~main, ~main, ~reverb, ~main, ~main, ~distortion, ~main, ~main, ~reverb, ~distortion, ~main, ~main, ~distortion, ~main, ~reverb], inf), Pseq([~main, ~main, ~main, ~distortion, ~main, ~main, ~reverb, ~main, ~main, ~distortion, ~reverb, ~main, ~main, ~reverb, ~main, ~distortion], inf), Pseq([~main, ~reverb, ~main, ~distortion, ~main, ~main, ~reverb, ~main, ~main, ~distortion, ~reverb, ~main, ~main, ~reverb, ~main, ~distortion], inf), ~main].choose,
					\pan, [Pseq([0, 0, 0, -1, 0, 0, 0.3, 0, 0, 0.5, 0, 0, 0.5, 0, 1, 0, Pwhite(-0.3, 0.3, 16)], inf), 0].choose * rrand(0.0, 0.9)
				));

				Pdef(\snare, Pbind(
					\instrument, Pseq(snareArray, inf),
					\dur, drumDur,
					\mul, 0.72 * 1.15,
					\pan, Pseq([-0.4, -0.3, -0.3, 0, 0, 0.2, 0.2, 0.2, 0.2, 0.2], inf),
					\out, ~main
				));


				Pdef(\snare2, Pbind(
					\instrument, Pseq(snare2Array, inf),
					\dur, drumDur,
					\mul, 0.95 * 1.15,
					\pan, Pwhite(-1.0, 1.0, inf) * rrand(0.0, 1.0),
					\out, ~distortion
				));


				Pdef(\hat, Pbind(
					\instrument, Pseq(hatArray, inf),
					\dur, drumDur * [Pseq([0.33, 0.33, 0.34], inf) * 2, 0.4, 0.5, 1, 1, 1, 2].choose,
					\dec, Pseq([0.1, 0.2, 0.025, 0.9, 0.025, 0.05, 0.1, 0.2, 0.4, 0.025, 0.1], inf),
					\mul, 0.35 * 1.15,
					\pan, Pseq([-0.3, 0, 0, 0.4, 0.4, 0.5, -0.8], inf),
					\out, ~reverb
				));

				Pdef(\pad, Pbind(
					\instrument, \pad,
					\dur, cD = [4, 2, 1, 0.5].choose * tSig,
					\atk, 3.1,
					\dec, 2.825 * tSig,
					\freq, Pseq(chords, inf) * 4,
					\mmul, Pwhite(0.01, 5.5, inf),
					\mul, 0.03 * rrand(1.0, 1.2),
					\am, 0.37,
					\pan, Pseq([-0.8, -0.4, 0, Pwhite(-0.4, 0.2, Pwhite(1, 3, 1)), 0.2, 0.9, Pwhite(-0.8, 1.0, Pwhite(1, 4, 1))], inf) * rrand(0.0, 0.8),
					\out, ~main
				));

				Pdef(\bass, Pbind(
					\instrument, \bass,
					\dur, cD,
					\atk, 0.05,
					\dec, 2.5 * tSig,
					\freq, Pseq([chords[0][0], chords[1][0], chords[2][0], chords[3][0]], inf) * 0.5,
					\mmul, Pwhite(0.01, 5.5, inf),
					\mul, 0.06,
					\am, 0.4,
					\pan, 0,
					\out, ~main
				));

				Pdef(\pluck, Pbind(
					\instrument, \pluck,
					\dur, tSig * Pseq([[0.25, 0.25, 0.5, 1, 0.25, 0.25, 0.25, 0.125, 0.125], [1, 0.5, 0.25, 0.125, 0.125, 0.25, 0.25, 0.25, 0.25, 0.5, 0.125, 0.125, 0.125, 0.125], [0.25, 0.25, 0.5, 0.25, 0.25, 1, 0.25, 0.25, 0.125, 0.125, 0.125, 0.125]].choose, inf) * [2, 4, 8, 4, 1, 2, 2].choose,
					\freq, Pseq(Array.fill([melody, rrand(3, 20)].choose, {scale[rrand(0, 6)]}), inf) * Prand([1, 2, 2, 2, 2, 4, 4, 8, 4, 4, 8, 2], inf) * 2,
					\dec, Pwhite(rrand(0.4, 0.8), rrand(0.81, 2.5), inf),
					\mul, 0.28,
					\out, ~reverb
				));

				Pdef(\chords, Pbind(
					\instrument, \pluck,
					\atk, [0.01, 0.01, 0.01, 0.01, 3].choose,
					\dur, cD,
					\dec, 2.125 * tSig,
					\mul, rrand(0.09, 0.14),
					\freq, Pseq(chords, inf) * [2, 4, 8, 4].choose,
					\out, ~main
				));


				Pdef(\perc, Pbind(
					\instrument, Pseq(percArray, inf),
					\dur, drumDur,
					\atk, Pwhite(0.001, 0.025, inf),
					\dec, Pwhite(0.05, 0.35, inf),
					\mul, 0.65,
					\out, ~reverb,
					\pan, Pwhite(-0.5, 0.5, inf),
				));

				OSCdef(\acid, {
					arg sig;
					~aC = (sig[3].abs * 35).clip2(1.0);
				}, '/acid');

				OSCdef(\lead, {
					arg sig;
					~bC = (sig[3].abs * 35).clip2(1.0);
				}, '/lead');

				OSCdef(\lead2, {
					arg sig;
					~aC = (sig[3].abs * 35).clip2(1.0);
				}, '/lead2');

				Ndef(\visual, {
					var sig;
					sig = In.ar(~visual, 2).sum;
					sig = [sig, Ndef(\acid).ar, Ndef(\lead).ar, Ndef(\reverb).ar, Ndef(\distortion).ar, Ndef(\lead2).ar].sum;
					sig = [sig, DelayN.ar(sig, 0.025, 0.025)];
					Out.ar(~visual, sig);
					sig = sig * 0.0001;
					Out.ar(~visual, sig);
				});
			};

			SynthDef(\main, {
				var sig;
				sig = In.ar(~main, 2) * 0.85;
				sig = MojiCompressor.ar(sig * 0.9, 0.55, 0.165, 1.25, 0.01, 0.01, 1.2) * 0.5;
				sig = Limiter.ar(sig, 0.8);
				Out.ar(0, sig);
			}).add;


			if(first >= 0){
				Synth(\main);
			};

			Ndef(\reverb).play;
			Ndef(\distortion).play;

			Ndef(\acid).play;
			Ndef(\lead).play;
			Ndef(\lead2).play;







			first = 0;






			Pdef(\bass).play(clock);
			Pdef(\pad).play(clock);
			Pdef(\kick).play(clock);
			Pdef(\snare).play(clock);
			Pdef(\snare2).play(clock);
			Pdef(\hat).play(clock);
			Pdef(\pluck).play(clock);
			Pdef(\perc).play(clock);
			Pdef(\chords).play(clock);






			if(drumBool <= 0){
				Pdef(\kick).stop;
				Pdef(\snare).stop;
				Pdef(\hat).stop;
				Pdef(\snare2).stop;
				Pdef(\perc).stop;
			};
			if(acidBool <= 0){
				Ndef(\acid).free;
			};
			if(lead2Bool <= 0){
				Ndef(\lead2).free;
			};
			if(padBool <= 0){
				Pdef(\pad).stop;
			}{
				Pdef(\chords).stop;
			};
			if(kickBool <= 0){
				Pdef(\kick).stop;
			};
			if(snareBool <= 0){
				Pdef(\snare).stop;
			};
			if(snare2Bool <= 0){
				Pdef(\snare).stop;
			};
			if(hatBool <= 0){
				Pdef(\hat).stop;
			};
			if(pluckBool <= 0){
				Pdef(\pluck).stop;
			};
			if(percBool <= 0){
				Pdef(\perc).stop;
			};
			if(bassBool <= 0){
				Pdef(\bass).stop;
			};
			if(chordBool <= 0){
				Pdef(\chords).stop;
			};

			Ndef(\visual).free;
			Ndef(\visual).play;

		};




		Task({



			loop{

				scope.scopeView.waveColors_([Color(~aC, ~bC, ~cC)]);

				wait(0.4);
			};
		}).play(AppClock);

		Task({
			loop{
				genLoop.();
				wait(tSig * [8, 4, 8, 4, 8, 8, 4, 4, 4, 16, 32, 8, 4, 4, 4, 8, 16, 8, 4, 8, 16].choose);
			}
		}).play(clock);

	}

}


