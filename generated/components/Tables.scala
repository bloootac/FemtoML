
package femtoml
object Tables {
val goto: Int => Int => Int = {
  case 0 => { case 31 => 9;  case 32 => 10;  case 33 => 11;  case 34 => 12;  case 42 => 13;  }
  case 4 => { case 32 => 17;  case 33 => 11;  case 34 => 12;  }
  case 6 => { case 42 => 21;  }
  case 11 => { case 34 => 26;  }
  case 14 => { case 32 => 30;  case 33 => 11;  case 34 => 12;  }
  case 15 => { case 38 => 36;  case 39 => 37;  case 40 => 38;  case 41 => 39;  }
  case 19 => { case 35 => 46;  case 36 => 47;  case 37 => 48;  case 44 => 49;  case 45 => 50;  }
  case 23 => { case 52 => 54;  case 53 => 55;  }
  case 25 => { case 31 => 56;  case 32 => 10;  case 33 => 11;  case 34 => 12;  case 42 => 13;  }
  case 27 => { case 42 => 57;  }
  case 28 => { case 31 => 58;  case 32 => 10;  case 33 => 11;  case 34 => 12;  case 42 => 13;  }
  case 29 => { case 42 => 59;  }
  case 31 => { case 41 => 61;  case 50 => 62;  case 51 => 63;  }
  case 32 => { case 38 => 64;  case 39 => 37;  case 40 => 38;  case 41 => 39;  }
  case 33 => { case 48 => 66;  case 49 => 67;  }
  case 41 => { case 32 => 69;  case 33 => 11;  case 34 => 12;  }
  case 44 => { case 36 => 71;  case 46 => 72;  case 47 => 73;  }
  case 45 => { case 35 => 74;  case 36 => 47;  }
  case 51 => { case 32 => 78;  case 33 => 11;  case 34 => 12;  }
  case 52 => { case 32 => 79;  case 33 => 11;  case 34 => 12;  }
  case 62 => { case 41 => 82;  }
  case 68 => { case 39 => 86;  case 40 => 38;  case 41 => 39;  }
  case 72 => { case 36 => 87;  }
  case 75 => { case 32 => 89;  case 33 => 11;  case 34 => 12;  }
  case 76 => { case 35 => 46;  case 36 => 47;  case 37 => 90;  }
  case 81 => { case 43 => 92;  case 54 => 93;  case 55 => 94;  }
  case 85 => { case 38 => 96;  case 39 => 37;  case 40 => 38;  case 41 => 39;  }
  case 91 => { case 41 => 97;  case 56 => 98;  case 57 => 99;  }
  case 98 => { case 41 => 101;  }
  case 100 => { case 43 => 102;  }
  case state => { case symbol => throw org.sufrin.scalalr.ErroneousGoto(state, symbol)}
  }

import org.sufrin.scalalr.Action._
val action: Int => Int => Action = {
  case 0 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(3);  case 6 => SHIFT(4);  case 12 => SHIFT(5);  case 19 => SHIFT(6);  case 22 => SHIFT(7);  case 26 => SHIFT(8);  case _ => REDUCE(31,1,0);  }
  case 1 => { case _ => REDUCE(34,10,1);  }
  case 2 => { case _ => REDUCE(34,11,1);  }
  case 3 => { case 17 => SHIFT(14);  case 18 => SHIFT(15);  case _ => REDUCE(34,12,1);  }
  case 4 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(16);  case 6 => SHIFT(4);  case 12 => SHIFT(5);  case 19 => SHIFT(6);  case _ => ERROR;  }
  case 5 => { case 5 => SHIFT(18);  case 6 => SHIFT(19);  case _ => ERROR;  }
  case 6 => { case 5 => SHIFT(20);  case 22 => SHIFT(7);  case 26 => SHIFT(8);  case _ => ERROR;  }
  case 7 => { case 5 => SHIFT(22);  case _ => ERROR;  }
  case 8 => { case 5 => SHIFT(23);  case _ => ERROR;  }
  case 9 => { case 0 => SHIFT(24);  case _ => ERROR;  }
  case 10 => { case 27 => SHIFT(25);  case _ => ERROR;  }
  case 11 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(16);  case 6 => SHIFT(4);  case _ => REDUCE(32,4,1);  }
  case 12 => { case _ => REDUCE(33,9,1);  }
  case 13 => { case 21 => SHIFT(27);  case 27 => SHIFT(28);  case 28 => SHIFT(29);  case _ => ERROR;  }
  case 14 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(16);  case 6 => SHIFT(4);  case 12 => SHIFT(5);  case 19 => SHIFT(6);  case _ => ERROR;  }
  case 15 => { case 5 => SHIFT(31);  case 6 => SHIFT(32);  case 16 => SHIFT(33);  case 23 => SHIFT(34);  case 24 => SHIFT(35);  case _ => ERROR;  }
  case 16 => { case _ => REDUCE(34,12,1);  }
  case 17 => { case 7 => SHIFT(40);  case _ => ERROR;  }
  case 18 => { case 13 => SHIFT(41);  case _ => ERROR;  }
  case 19 => { case 3 => SHIFT(42);  case 4 => SHIFT(43);  case 5 => SHIFT(44);  case 6 => SHIFT(45);  case _ => REDUCE(45,40,0);  }
  case 20 => { case 17 => SHIFT(14);  case 18 => SHIFT(15);  case _ => ERROR;  }
  case 21 => { case 20 => SHIFT(51);  case 21 => SHIFT(27);  case 28 => SHIFT(29);  case _ => ERROR;  }
  case 22 => { case 17 => SHIFT(52);  case _ => ERROR;  }
  case 23 => { case 5 => SHIFT(53);  case _ => REDUCE(53,54,0);  }
  case 24 => { case _ => ACCEPT;  }
  case 25 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(3);  case 6 => SHIFT(4);  case 12 => SHIFT(5);  case 19 => SHIFT(6);  case 22 => SHIFT(7);  case 26 => SHIFT(8);  case _ => REDUCE(31,1,0);  }
  case 26 => { case _ => REDUCE(33,8,2);  }
  case 27 => { case 5 => SHIFT(20);  case 22 => SHIFT(7);  case 26 => SHIFT(8);  case _ => ERROR;  }
  case 28 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(3);  case 6 => SHIFT(4);  case 12 => SHIFT(5);  case 19 => SHIFT(6);  case 22 => SHIFT(7);  case 26 => SHIFT(8);  case _ => REDUCE(31,1,0);  }
  case 29 => { case 5 => SHIFT(20);  case 22 => SHIFT(7);  case 26 => SHIFT(8);  case _ => ERROR;  }
  case 30 => { case _ => REDUCE(42,31,3);  }
  case 31 => { case 5 => SHIFT(60);  case 6 => SHIFT(32);  case 23 => SHIFT(34);  case 24 => SHIFT(35);  case _ => REDUCE(41,29,1);  }
  case 32 => { case 5 => SHIFT(31);  case 6 => SHIFT(32);  case 16 => SHIFT(33);  case 23 => SHIFT(34);  case 24 => SHIFT(35);  case _ => ERROR;  }
  case 33 => { case 5 => SHIFT(65);  case _ => REDUCE(49,47,0);  }
  case 34 => { case _ => REDUCE(41,27,1);  }
  case 35 => { case _ => REDUCE(41,28,1);  }
  case 36 => { case _ => REDUCE(42,35,3);  }
  case 37 => { case _ => REDUCE(38,21,1);  }
  case 38 => { case 29 => SHIFT(68);  case _ => REDUCE(39,24,1);  }
  case 39 => { case _ => REDUCE(40,26,1);  }
  case 40 => { case _ => REDUCE(34,13,3);  }
  case 41 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(16);  case 6 => SHIFT(4);  case 12 => SHIFT(5);  case 19 => SHIFT(6);  case _ => ERROR;  }
  case 42 => { case _ => REDUCE(36,16,1);  }
  case 43 => { case _ => REDUCE(36,17,1);  }
  case 44 => { case 3 => SHIFT(42);  case 4 => SHIFT(43);  case 5 => SHIFT(70);  case 6 => SHIFT(45);  case _ => REDUCE(36,18,1);  }
  case 45 => { case 3 => SHIFT(42);  case 4 => SHIFT(43);  case 5 => SHIFT(44);  case 6 => SHIFT(45);  case _ => ERROR;  }
  case 46 => { case 29 => SHIFT(75);  case _ => ERROR;  }
  case 47 => { case _ => REDUCE(35,15,1);  }
  case 48 => { case _ => REDUCE(44,38,1);  }
  case 49 => { case 15 => SHIFT(76);  case _ => REDUCE(45,41,1);  }
  case 50 => { case 7 => SHIFT(77);  case _ => ERROR;  }
  case 51 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(16);  case 6 => SHIFT(4);  case 12 => SHIFT(5);  case 19 => SHIFT(6);  case _ => ERROR;  }
  case 52 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(16);  case 6 => SHIFT(4);  case 12 => SHIFT(5);  case 19 => SHIFT(6);  case _ => ERROR;  }
  case 53 => { case _ => REDUCE(52,52,1);  }
  case 54 => { case 5 => SHIFT(80);  case _ => REDUCE(53,55,1);  }
  case 55 => { case 17 => SHIFT(81);  case _ => ERROR;  }
  case 56 => { case _ => REDUCE(31,2,3);  }
  case 57 => { case _ => REDUCE(42,32,3);  }
  case 58 => { case _ => REDUCE(31,3,3);  }
  case 59 => { case _ => REDUCE(42,33,3);  }
  case 60 => { case _ => REDUCE(41,29,1);  }
  case 61 => { case _ => REDUCE(50,49,1);  }
  case 62 => { case 5 => SHIFT(60);  case 6 => SHIFT(32);  case 23 => SHIFT(34);  case 24 => SHIFT(35);  case _ => REDUCE(51,51,1);  }
  case 63 => { case _ => REDUCE(40,25,2);  }
  case 64 => { case 7 => SHIFT(83);  case _ => ERROR;  }
  case 65 => { case _ => REDUCE(48,45,1);  }
  case 66 => { case 14 => SHIFT(84);  case _ => REDUCE(49,48,1);  }
  case 67 => { case 13 => SHIFT(85);  case _ => ERROR;  }
  case 68 => { case 5 => SHIFT(31);  case 6 => SHIFT(32);  case 23 => SHIFT(34);  case 24 => SHIFT(35);  case _ => ERROR;  }
  case 69 => { case _ => REDUCE(32,5,4);  }
  case 70 => { case _ => REDUCE(36,18,1);  }
  case 71 => { case _ => REDUCE(46,42,1);  }
  case 72 => { case 3 => SHIFT(42);  case 4 => SHIFT(43);  case 5 => SHIFT(70);  case 6 => SHIFT(45);  case _ => REDUCE(47,44,1);  }
  case 73 => { case _ => REDUCE(35,14,2);  }
  case 74 => { case 7 => SHIFT(88);  case _ => ERROR;  }
  case 75 => { case 3 => SHIFT(1);  case 4 => SHIFT(2);  case 5 => SHIFT(16);  case 6 => SHIFT(4);  case 12 => SHIFT(5);  case 19 => SHIFT(6);  case _ => ERROR;  }
  case 76 => { case 3 => SHIFT(42);  case 4 => SHIFT(43);  case 5 => SHIFT(44);  case 6 => SHIFT(45);  case _ => ERROR;  }
  case 77 => { case _ => REDUCE(32,6,4);  }
  case 78 => { case _ => REDUCE(32,7,4);  }
  case 79 => { case _ => REDUCE(42,34,4);  }
  case 80 => { case _ => REDUCE(52,53,2);  }
  case 81 => { case 5 => SHIFT(91);  case _ => ERROR;  }
  case 82 => { case _ => REDUCE(50,50,2);  }
  case 83 => { case _ => REDUCE(41,30,3);  }
  case 84 => { case 5 => SHIFT(95);  case _ => ERROR;  }
  case 85 => { case 5 => SHIFT(31);  case 6 => SHIFT(32);  case 16 => SHIFT(33);  case 23 => SHIFT(34);  case 24 => SHIFT(35);  case _ => ERROR;  }
  case 86 => { case _ => REDUCE(39,23,3);  }
  case 87 => { case _ => REDUCE(46,43,2);  }
  case 88 => { case _ => REDUCE(36,19,3);  }
  case 89 => { case _ => REDUCE(37,20,3);  }
  case 90 => { case _ => REDUCE(44,39,3);  }
  case 91 => { case 5 => SHIFT(60);  case 6 => SHIFT(32);  case 23 => SHIFT(34);  case 24 => SHIFT(35);  case _ => REDUCE(57,61,0);  }
  case 92 => { case _ => REDUCE(54,56,1);  }
  case 93 => { case 15 => SHIFT(100);  case _ => REDUCE(55,58,1);  }
  case 94 => { case _ => REDUCE(42,36,5);  }
  case 95 => { case _ => REDUCE(48,46,3);  }
  case 96 => { case _ => REDUCE(38,22,4);  }
  case 97 => { case _ => REDUCE(56,59,1);  }
  case 98 => { case 5 => SHIFT(60);  case 6 => SHIFT(32);  case 23 => SHIFT(34);  case 24 => SHIFT(35);  case _ => REDUCE(57,62,1);  }
  case 99 => { case _ => REDUCE(43,37,2);  }
  case 100 => { case 5 => SHIFT(91);  case _ => ERROR;  }
  case 101 => { case _ => REDUCE(56,60,2);  }
  case 102 => { case _ => REDUCE(54,57,3);  }
  case _ => { case _ => ERROR }
  }
}
