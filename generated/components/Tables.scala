
package femtoml
object Tables {
val goto: Int => Int => Int = {
  case 0 => { case 32 => 10;  case 33 => 11;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  case 47 => 16;  }
  case 4 => { case 33 => 20;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 5 => { case 33 => 22;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  case 38 => 23;  }
  case 7 => { case 47 => 27;  }
  case 13 => { case 36 => 33;  case 37 => 15;  }
  case 17 => { case 33 => 37;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 18 => { case 43 => 43;  case 44 => 44;  case 45 => 45;  case 46 => 46;  }
  case 25 => { case 39 => 57;  case 40 => 58;  case 41 => 59;  case 42 => 60;  case 49 => 61;  case 50 => 62;  }
  case 29 => { case 57 => 66;  case 58 => 67;  }
  case 31 => { case 32 => 68;  case 33 => 11;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  case 47 => 16;  }
  case 32 => { case 34 => 69;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 34 => { case 47 => 70;  }
  case 35 => { case 32 => 71;  case 33 => 11;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  case 47 => 16;  }
  case 36 => { case 47 => 72;  }
  case 38 => { case 46 => 74;  case 55 => 75;  case 56 => 76;  }
  case 39 => { case 43 => 77;  case 44 => 44;  case 45 => 45;  case 46 => 46;  }
  case 40 => { case 53 => 79;  case 54 => 80;  }
  case 48 => { case 33 => 82;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 49 => { case 33 => 22;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  case 38 => 83;  }
  case 51 => { case 33 => 84;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 54 => { case 41 => 86;  case 51 => 87;  case 52 => 88;  }
  case 55 => { case 39 => 89;  case 40 => 58;  case 41 => 59;  }
  case 63 => { case 33 => 95;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 64 => { case 33 => 96;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 75 => { case 46 => 99;  }
  case 81 => { case 44 => 103;  case 45 => 45;  case 46 => 46;  }
  case 87 => { case 41 => 105;  }
  case 91 => { case 33 => 107;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 92 => { case 39 => 108;  case 40 => 58;  case 41 => 59;  }
  case 93 => { case 39 => 57;  case 40 => 58;  case 41 => 59;  case 42 => 109;  }
  case 98 => { case 48 => 111;  case 59 => 112;  case 60 => 113;  }
  case 102 => { case 43 => 115;  case 44 => 44;  case 45 => 45;  case 46 => 46;  }
  case 110 => { case 46 => 116;  case 61 => 117;  case 62 => 118;  }
  case 117 => { case 46 => 120;  }
  case 119 => { case 48 => 121;  }
  case state => { case symbol => throw org.sufrin.scalalr.ErroneousGoto(state, symbol)}
  }

import org.sufrin.scalalr.Action._
val action: Int => Int => Action = {
  case 0 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(3);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case 22 => SHIFT(8);  case 26 => SHIFT(9);  case _ => REDUCE(32,1,0);  }
  case 1 => { case _ => REDUCE(36,12,1);  }
  case 2 => { case _ => REDUCE(36,13,1);  }
  case 3 => { case 17 => SHIFT(17);  case 18 => SHIFT(18);  case _ => REDUCE(36,14,1);  }
  case 4 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 5 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 9 => SHIFT(21);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 6 => { case 5 => SHIFT(24);  case 6 => SHIFT(25);  case _ => ERROR;  }
  case 7 => { case 5 => SHIFT(26);  case 22 => SHIFT(8);  case 26 => SHIFT(9);  case _ => ERROR;  }
  case 8 => { case 5 => SHIFT(28);  case _ => ERROR;  }
  case 9 => { case 5 => SHIFT(29);  case _ => ERROR;  }
  case 10 => { case 0 => SHIFT(30);  case _ => ERROR;  }
  case 11 => { case 27 => SHIFT(31);  case _ => ERROR;  }
  case 12 => { case _ => REDUCE(33,4,1);  }
  case 13 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 29 => SHIFT(32);  case _ => REDUCE(34,9,1);  }
  case 14 => { case _ => REDUCE(35,11,1);  }
  case 15 => { case _ => REDUCE(36,15,1);  }
  case 16 => { case 21 => SHIFT(34);  case 27 => SHIFT(35);  case 28 => SHIFT(36);  case _ => ERROR;  }
  case 17 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 18 => { case 5 => SHIFT(38);  case 6 => SHIFT(39);  case 16 => SHIFT(40);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => ERROR;  }
  case 19 => { case _ => REDUCE(36,14,1);  }
  case 20 => { case 7 => SHIFT(47);  case 14 => SHIFT(48);  case _ => ERROR;  }
  case 21 => { case _ => REDUCE(37,18,2);  }
  case 22 => { case 14 => SHIFT(49);  case _ => REDUCE(38,21,1);  }
  case 23 => { case 9 => SHIFT(50);  case _ => ERROR;  }
  case 24 => { case 13 => SHIFT(51);  case _ => ERROR;  }
  case 25 => { case 3 => SHIFT(52);  case 4 => SHIFT(53);  case 5 => SHIFT(54);  case 6 => SHIFT(55);  case 8 => SHIFT(56);  case _ => REDUCE(50,51,0);  }
  case 26 => { case 17 => SHIFT(17);  case 18 => SHIFT(18);  case _ => ERROR;  }
  case 27 => { case 20 => SHIFT(63);  case 21 => SHIFT(34);  case 28 => SHIFT(36);  case _ => ERROR;  }
  case 28 => { case 17 => SHIFT(64);  case _ => ERROR;  }
  case 29 => { case 5 => SHIFT(65);  case _ => REDUCE(58,65,0);  }
  case 30 => { case _ => ACCEPT;  }
  case 31 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(3);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case 22 => SHIFT(8);  case 26 => SHIFT(9);  case _ => REDUCE(32,1,0);  }
  case 32 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case _ => ERROR;  }
  case 33 => { case _ => REDUCE(35,10,2);  }
  case 34 => { case 5 => SHIFT(26);  case 22 => SHIFT(8);  case 26 => SHIFT(9);  case _ => ERROR;  }
  case 35 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(3);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case 22 => SHIFT(8);  case 26 => SHIFT(9);  case _ => REDUCE(32,1,0);  }
  case 36 => { case 5 => SHIFT(26);  case 22 => SHIFT(8);  case 26 => SHIFT(9);  case _ => ERROR;  }
  case 37 => { case _ => REDUCE(47,42,3);  }
  case 38 => { case 5 => SHIFT(73);  case 6 => SHIFT(39);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => REDUCE(46,40,1);  }
  case 39 => { case 5 => SHIFT(38);  case 6 => SHIFT(39);  case 16 => SHIFT(40);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => ERROR;  }
  case 40 => { case 5 => SHIFT(78);  case _ => REDUCE(54,58,0);  }
  case 41 => { case _ => REDUCE(46,38,1);  }
  case 42 => { case _ => REDUCE(46,39,1);  }
  case 43 => { case _ => REDUCE(47,46,3);  }
  case 44 => { case _ => REDUCE(43,32,1);  }
  case 45 => { case 30 => SHIFT(81);  case _ => REDUCE(44,35,1);  }
  case 46 => { case _ => REDUCE(45,37,1);  }
  case 47 => { case _ => REDUCE(36,17,3);  }
  case 48 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 49 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 50 => { case _ => REDUCE(37,19,3);  }
  case 51 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 52 => { case _ => REDUCE(41,26,1);  }
  case 53 => { case _ => REDUCE(41,27,1);  }
  case 54 => { case 3 => SHIFT(52);  case 4 => SHIFT(53);  case 5 => SHIFT(85);  case 6 => SHIFT(55);  case 8 => SHIFT(56);  case _ => REDUCE(41,28,1);  }
  case 55 => { case 3 => SHIFT(52);  case 4 => SHIFT(53);  case 5 => SHIFT(54);  case 6 => SHIFT(55);  case 8 => SHIFT(56);  case _ => ERROR;  }
  case 56 => { case 9 => SHIFT(90);  case _ => ERROR;  }
  case 57 => { case 30 => SHIFT(91);  case _ => ERROR;  }
  case 58 => { case 29 => SHIFT(92);  case _ => REDUCE(39,23,1);  }
  case 59 => { case _ => REDUCE(40,25,1);  }
  case 60 => { case _ => REDUCE(49,49,1);  }
  case 61 => { case 15 => SHIFT(93);  case _ => REDUCE(50,52,1);  }
  case 62 => { case 7 => SHIFT(94);  case _ => ERROR;  }
  case 63 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 64 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 65 => { case _ => REDUCE(57,63,1);  }
  case 66 => { case 5 => SHIFT(97);  case _ => REDUCE(58,66,1);  }
  case 67 => { case 17 => SHIFT(98);  case _ => ERROR;  }
  case 68 => { case _ => REDUCE(32,2,3);  }
  case 69 => { case _ => REDUCE(34,8,3);  }
  case 70 => { case _ => REDUCE(47,43,3);  }
  case 71 => { case _ => REDUCE(32,3,3);  }
  case 72 => { case _ => REDUCE(47,44,3);  }
  case 73 => { case _ => REDUCE(46,40,1);  }
  case 74 => { case _ => REDUCE(55,60,1);  }
  case 75 => { case 5 => SHIFT(73);  case 6 => SHIFT(39);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => REDUCE(56,62,1);  }
  case 76 => { case _ => REDUCE(45,36,2);  }
  case 77 => { case 7 => SHIFT(100);  case _ => ERROR;  }
  case 78 => { case _ => REDUCE(53,56,1);  }
  case 79 => { case 14 => SHIFT(101);  case _ => REDUCE(54,59,1);  }
  case 80 => { case 13 => SHIFT(102);  case _ => ERROR;  }
  case 81 => { case 5 => SHIFT(38);  case 6 => SHIFT(39);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => ERROR;  }
  case 82 => { case 7 => SHIFT(104);  case _ => ERROR;  }
  case 83 => { case _ => REDUCE(38,20,3);  }
  case 84 => { case _ => REDUCE(33,5,4);  }
  case 85 => { case _ => REDUCE(41,28,1);  }
  case 86 => { case _ => REDUCE(51,53,1);  }
  case 87 => { case 3 => SHIFT(52);  case 4 => SHIFT(53);  case 5 => SHIFT(85);  case 6 => SHIFT(55);  case 8 => SHIFT(56);  case _ => REDUCE(52,55,1);  }
  case 88 => { case _ => REDUCE(40,24,2);  }
  case 89 => { case 7 => SHIFT(106);  case _ => ERROR;  }
  case 90 => { case _ => REDUCE(41,29,2);  }
  case 91 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 92 => { case 3 => SHIFT(52);  case 4 => SHIFT(53);  case 5 => SHIFT(54);  case 6 => SHIFT(55);  case 8 => SHIFT(56);  case _ => ERROR;  }
  case 93 => { case 3 => SHIFT(52);  case 4 => SHIFT(53);  case 5 => SHIFT(54);  case 6 => SHIFT(55);  case 8 => SHIFT(56);  case _ => ERROR;  }
  case 94 => { case _ => REDUCE(33,6,4);  }
  case 95 => { case _ => REDUCE(33,7,4);  }
  case 96 => { case _ => REDUCE(47,45,4);  }
  case 97 => { case _ => REDUCE(57,64,2);  }
  case 98 => { case 5 => SHIFT(110);  case _ => ERROR;  }
  case 99 => { case _ => REDUCE(55,61,2);  }
  case 100 => { case _ => REDUCE(46,41,3);  }
  case 101 => { case 5 => SHIFT(114);  case _ => ERROR;  }
  case 102 => { case 5 => SHIFT(38);  case 6 => SHIFT(39);  case 16 => SHIFT(40);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => ERROR;  }
  case 103 => { case _ => REDUCE(44,34,3);  }
  case 104 => { case _ => REDUCE(36,16,5);  }
  case 105 => { case _ => REDUCE(51,54,2);  }
  case 106 => { case _ => REDUCE(41,30,3);  }
  case 107 => { case _ => REDUCE(42,31,3);  }
  case 108 => { case _ => REDUCE(39,22,3);  }
  case 109 => { case _ => REDUCE(49,50,3);  }
  case 110 => { case 5 => SHIFT(73);  case 6 => SHIFT(39);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => REDUCE(62,72,0);  }
  case 111 => { case _ => REDUCE(59,67,1);  }
  case 112 => { case 15 => SHIFT(119);  case _ => REDUCE(60,69,1);  }
  case 113 => { case _ => REDUCE(47,47,5);  }
  case 114 => { case _ => REDUCE(53,57,3);  }
  case 115 => { case _ => REDUCE(43,33,4);  }
  case 116 => { case _ => REDUCE(61,70,1);  }
  case 117 => { case 5 => SHIFT(73);  case 6 => SHIFT(39);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => REDUCE(62,73,1);  }
  case 118 => { case _ => REDUCE(48,48,2);  }
  case 119 => { case 5 => SHIFT(110);  case _ => ERROR;  }
  case 120 => { case _ => REDUCE(61,71,2);  }
  case 121 => { case _ => REDUCE(59,68,3);  }
  case _ => { case _ => ERROR }
  }
}
