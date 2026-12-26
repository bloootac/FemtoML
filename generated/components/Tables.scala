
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
  case 25 => { case 39 => 56;  case 40 => 57;  case 41 => 58;  case 42 => 59;  case 49 => 60;  case 50 => 61;  }
  case 29 => { case 57 => 65;  case 58 => 66;  }
  case 31 => { case 32 => 67;  case 33 => 11;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  case 47 => 16;  }
  case 32 => { case 34 => 68;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 34 => { case 47 => 69;  }
  case 35 => { case 32 => 70;  case 33 => 11;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  case 47 => 16;  }
  case 36 => { case 47 => 71;  }
  case 38 => { case 46 => 73;  case 55 => 74;  case 56 => 75;  }
  case 39 => { case 43 => 76;  case 44 => 44;  case 45 => 45;  case 46 => 46;  }
  case 40 => { case 53 => 78;  case 54 => 79;  }
  case 48 => { case 33 => 81;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 49 => { case 33 => 22;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  case 38 => 82;  }
  case 51 => { case 33 => 83;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 54 => { case 41 => 85;  case 51 => 86;  case 52 => 87;  }
  case 55 => { case 39 => 88;  case 40 => 57;  case 41 => 58;  }
  case 62 => { case 33 => 93;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 63 => { case 33 => 94;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 74 => { case 46 => 97;  }
  case 80 => { case 44 => 101;  case 45 => 45;  case 46 => 46;  }
  case 86 => { case 41 => 103;  }
  case 89 => { case 33 => 105;  case 34 => 12;  case 35 => 13;  case 36 => 14;  case 37 => 15;  }
  case 90 => { case 39 => 106;  case 40 => 57;  case 41 => 58;  }
  case 91 => { case 39 => 56;  case 40 => 57;  case 41 => 58;  case 42 => 107;  }
  case 96 => { case 48 => 109;  case 59 => 110;  case 60 => 111;  }
  case 100 => { case 43 => 113;  case 44 => 44;  case 45 => 45;  case 46 => 46;  }
  case 108 => { case 46 => 114;  case 61 => 115;  case 62 => 116;  }
  case 115 => { case 46 => 118;  }
  case 117 => { case 48 => 119;  }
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
  case 25 => { case 3 => SHIFT(52);  case 4 => SHIFT(53);  case 5 => SHIFT(54);  case 6 => SHIFT(55);  case _ => REDUCE(50,50,0);  }
  case 26 => { case 17 => SHIFT(17);  case 18 => SHIFT(18);  case _ => ERROR;  }
  case 27 => { case 20 => SHIFT(62);  case 21 => SHIFT(34);  case 28 => SHIFT(36);  case _ => ERROR;  }
  case 28 => { case 17 => SHIFT(63);  case _ => ERROR;  }
  case 29 => { case 5 => SHIFT(64);  case _ => REDUCE(58,64,0);  }
  case 30 => { case _ => ACCEPT;  }
  case 31 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(3);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case 22 => SHIFT(8);  case 26 => SHIFT(9);  case _ => REDUCE(32,1,0);  }
  case 32 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case _ => ERROR;  }
  case 33 => { case _ => REDUCE(35,10,2);  }
  case 34 => { case 5 => SHIFT(26);  case 22 => SHIFT(8);  case 26 => SHIFT(9);  case _ => ERROR;  }
  case 35 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(3);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case 22 => SHIFT(8);  case 26 => SHIFT(9);  case _ => REDUCE(32,1,0);  }
  case 36 => { case 5 => SHIFT(26);  case 22 => SHIFT(8);  case 26 => SHIFT(9);  case _ => ERROR;  }
  case 37 => { case _ => REDUCE(47,41,3);  }
  case 38 => { case 5 => SHIFT(72);  case 6 => SHIFT(39);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => REDUCE(46,39,1);  }
  case 39 => { case 5 => SHIFT(38);  case 6 => SHIFT(39);  case 16 => SHIFT(40);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => ERROR;  }
  case 40 => { case 5 => SHIFT(77);  case _ => REDUCE(54,57,0);  }
  case 41 => { case _ => REDUCE(46,37,1);  }
  case 42 => { case _ => REDUCE(46,38,1);  }
  case 43 => { case _ => REDUCE(47,45,3);  }
  case 44 => { case _ => REDUCE(43,31,1);  }
  case 45 => { case 30 => SHIFT(80);  case _ => REDUCE(44,34,1);  }
  case 46 => { case _ => REDUCE(45,36,1);  }
  case 47 => { case _ => REDUCE(36,17,3);  }
  case 48 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 49 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 50 => { case _ => REDUCE(37,19,3);  }
  case 51 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 52 => { case _ => REDUCE(41,26,1);  }
  case 53 => { case _ => REDUCE(41,27,1);  }
  case 54 => { case 3 => SHIFT(52);  case 4 => SHIFT(53);  case 5 => SHIFT(84);  case 6 => SHIFT(55);  case _ => REDUCE(41,28,1);  }
  case 55 => { case 3 => SHIFT(52);  case 4 => SHIFT(53);  case 5 => SHIFT(54);  case 6 => SHIFT(55);  case _ => ERROR;  }
  case 56 => { case 30 => SHIFT(89);  case _ => ERROR;  }
  case 57 => { case 29 => SHIFT(90);  case _ => REDUCE(39,23,1);  }
  case 58 => { case _ => REDUCE(40,25,1);  }
  case 59 => { case _ => REDUCE(49,48,1);  }
  case 60 => { case 15 => SHIFT(91);  case _ => REDUCE(50,51,1);  }
  case 61 => { case 7 => SHIFT(92);  case _ => ERROR;  }
  case 62 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 63 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 64 => { case _ => REDUCE(57,62,1);  }
  case 65 => { case 5 => SHIFT(95);  case _ => REDUCE(58,65,1);  }
  case 66 => { case 17 => SHIFT(96);  case _ => ERROR;  }
  case 67 => { case _ => REDUCE(32,2,3);  }
  case 68 => { case _ => REDUCE(34,8,3);  }
  case 69 => { case _ => REDUCE(47,42,3);  }
  case 70 => { case _ => REDUCE(32,3,3);  }
  case 71 => { case _ => REDUCE(47,43,3);  }
  case 72 => { case _ => REDUCE(46,39,1);  }
  case 73 => { case _ => REDUCE(55,59,1);  }
  case 74 => { case 5 => SHIFT(72);  case 6 => SHIFT(39);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => REDUCE(56,61,1);  }
  case 75 => { case _ => REDUCE(45,35,2);  }
  case 76 => { case 7 => SHIFT(98);  case _ => ERROR;  }
  case 77 => { case _ => REDUCE(53,55,1);  }
  case 78 => { case 14 => SHIFT(99);  case _ => REDUCE(54,58,1);  }
  case 79 => { case 13 => SHIFT(100);  case _ => ERROR;  }
  case 80 => { case 5 => SHIFT(38);  case 6 => SHIFT(39);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => ERROR;  }
  case 81 => { case 7 => SHIFT(102);  case _ => ERROR;  }
  case 82 => { case _ => REDUCE(38,20,3);  }
  case 83 => { case _ => REDUCE(33,5,4);  }
  case 84 => { case _ => REDUCE(41,28,1);  }
  case 85 => { case _ => REDUCE(51,52,1);  }
  case 86 => { case 3 => SHIFT(52);  case 4 => SHIFT(53);  case 5 => SHIFT(84);  case 6 => SHIFT(55);  case _ => REDUCE(52,54,1);  }
  case 87 => { case _ => REDUCE(40,24,2);  }
  case 88 => { case 7 => SHIFT(104);  case _ => ERROR;  }
  case 89 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(19);  case 6 => SHIFT(4);  case 8 => SHIFT(5);  case 12 => SHIFT(6);  case 19 => SHIFT(7);  case _ => ERROR;  }
  case 90 => { case 3 => SHIFT(52);  case 4 => SHIFT(53);  case 5 => SHIFT(54);  case 6 => SHIFT(55);  case _ => ERROR;  }
  case 91 => { case 3 => SHIFT(52);  case 4 => SHIFT(53);  case 5 => SHIFT(54);  case 6 => SHIFT(55);  case _ => ERROR;  }
  case 92 => { case _ => REDUCE(33,6,4);  }
  case 93 => { case _ => REDUCE(33,7,4);  }
  case 94 => { case _ => REDUCE(47,44,4);  }
  case 95 => { case _ => REDUCE(57,63,2);  }
  case 96 => { case 5 => SHIFT(108);  case _ => ERROR;  }
  case 97 => { case _ => REDUCE(55,60,2);  }
  case 98 => { case _ => REDUCE(46,40,3);  }
  case 99 => { case 5 => SHIFT(112);  case _ => ERROR;  }
  case 100 => { case 5 => SHIFT(38);  case 6 => SHIFT(39);  case 16 => SHIFT(40);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => ERROR;  }
  case 101 => { case _ => REDUCE(44,33,3);  }
  case 102 => { case _ => REDUCE(36,16,5);  }
  case 103 => { case _ => REDUCE(51,53,2);  }
  case 104 => { case _ => REDUCE(41,29,3);  }
  case 105 => { case _ => REDUCE(42,30,3);  }
  case 106 => { case _ => REDUCE(39,22,3);  }
  case 107 => { case _ => REDUCE(49,49,3);  }
  case 108 => { case 5 => SHIFT(72);  case 6 => SHIFT(39);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => REDUCE(62,71,0);  }
  case 109 => { case _ => REDUCE(59,66,1);  }
  case 110 => { case 15 => SHIFT(117);  case _ => REDUCE(60,68,1);  }
  case 111 => { case _ => REDUCE(47,46,5);  }
  case 112 => { case _ => REDUCE(53,56,3);  }
  case 113 => { case _ => REDUCE(43,32,4);  }
  case 114 => { case _ => REDUCE(61,69,1);  }
  case 115 => { case 5 => SHIFT(72);  case 6 => SHIFT(39);  case 23 => SHIFT(41);  case 24 => SHIFT(42);  case _ => REDUCE(62,72,1);  }
  case 116 => { case _ => REDUCE(48,47,2);  }
  case 117 => { case 5 => SHIFT(108);  case _ => ERROR;  }
  case 118 => { case _ => REDUCE(61,70,2);  }
  case 119 => { case _ => REDUCE(59,67,3);  }
  case _ => { case _ => ERROR }
  }
}
