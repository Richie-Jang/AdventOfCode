package main

import (
	"bufio"
	"fmt"
	"math"
	"os"
	"slices"
	"sort"
	"strconv"
	"strings"

	"github.com/lock14/collections/arraydeque"
	"github.com/lock14/collections/hashset"
	"github.com/samber/lo"
)

func toInt(s string) int {
	return lo.Must(strconv.Atoi(s))
}

func make_grid(is_test bool) (center int, grid [][]int) {
	in_file := lo.Ternary(is_test, "test_input.txt", "input.txt")
	f := lo.Must(os.Open(in_file))
	defer f.Close()
	br := bufio.NewScanner(f)
	defer br.Err()

	adjs := make(map[int][]int)
	all_pts := hashset.New[int]()

	// loading file
	for br.Scan() {
		t := br.Text()
		if t == "" {
			continue
		}
		s1 := strings.Split(t, "-")
		p1 := toInt(s1[0])
		// add all_pts
		all_pts.Add(p1)
		s2 := strings.Split(s1[1], ",")
		pts2 := lo.Map(s2, func(s string, _ int) int {
			return toInt(s)
		})
		adjs[p1] = append(adjs[p1], pts2...)
		for _, p := range pts2 {
			// add all_pts
			all_pts.Add(p)
			adjs[p] = append(adjs[p], p1)
		}
	}

	fmt.Printf("564 => %v\n", adjs[564])
	fmt.Printf("423 =>  %v\n", adjs[423])

	node_count := len(adjs)
	fmt.Println("node count ", node_count)

	pts_count := all_pts.Size()
	side_len := int(math.Sqrt(float64(pts_count)))

	grid = make([][]int, side_len)
	for y := range grid {
		grid[y] = make([]int, side_len)
	}

	// search corner single point
	fill_grid := func(step int, checked_all *hashset.HashSet[int]) {
		if step == 0 {
			//setup first_corner
			rrr := make([]int, 0, 4)
			for k, v := range adjs {
				if len(v) == 2 {
					//grid[step][step] = k
					//break
					rrr = append(rrr, k)
				}
			}
			sort.Ints(rrr)
			grid[step][step] = rrr[0]
		} else {
			// rest
			a1 := grid[step-1][step]
			b1 := grid[step][step-1]

			fps := lo.Intersect(adjs[a1], adjs[b1])
			fmt.Printf("inter step: %d-%d ==> %d, %v\n", a1, b1, step, fps)
			fp := fps[0]
			grid[step][step] = fp
		}

		// pointer move directions
		dirs := [][2]int{{0, 1}, {1, 0}, {0, -1}, {-1, 0}}
		cross := [][2]int{{-1, 0}, {0, 1}, {1, 0}, {0, -1}}
		cur_dir_idx := 0

		queue := arraydeque.New[int]()
		seens := hashset.New[int]()
		queue.AddBack(grid[step][step])
		seens.Add(grid[step][step])
		cx, cy := step, step

		update_pos := func(v int) {
			d := dirs[cur_dir_idx]
			cy += d[0]
			cx += d[1]
			grid[cy][cx] = v
		}

		for queue.Size() > 0 {
			cur := queue.Pop()
			nxs := adjs[cur]
			if step == 0 {
				for _, nx := range nxs {
					if seens.Contains(nx) {
						continue
					}
					// searched side
					if len(adjs[nx]) == 3 {
						update_pos(nx)
						queue.Add(nx)
						seens.Add(nx)
						break
					}
					// reaching corner
					if len(adjs[nx]) == 2 {
						update_pos(nx)
						queue.Add(nx)
						seens.Add(nx)
						cur_dir_idx += 1
						break
					}
				}
			} else {
				// next
				//change pos
				ddd := dirs[cur_dir_idx]
				cy += ddd[0]
				cx += ddd[1]
				if grid[cy][cx] != 0 {
					cy -= ddd[0]
					cx -= ddd[1]
					if cur_dir_idx == 3 {
						break
					}
					cur_dir_idx++
					ddd = dirs[cur_dir_idx]
					cy += ddd[0]
					cx += ddd[1]
				}
				cr := cross[cur_dir_idx]
				pos := [2]int{cy + cr[0], cx + cr[1]}
				pre := grid[pos[0]][pos[1]]
				v := adjs[pre][0]
				grid[cy][cx] = v
				queue.Add(v)
				seens.Add(v)
			}

		}

		// fill side done
		//fmt.Println("side done", seens.String())
		// adjs removed
		seens_all := slices.Collect(seens.All())
		for k, ar := range adjs {
			d1, _ := lo.Difference(ar, seens_all)
			adjs[k] = d1
		}
		checked_all.AddAll(seens.All())
	} // inner func

	check_all_pts := hashset.New[int]()

	for i := range side_len / 2 {
		fill_grid(i, check_all_pts)
	}

	// set middle point
	//fmt.Println(all_pts.String())
	//fmt.Println(check_all_pts.String())
	all_pts.RemoveAll(check_all_pts)
	vs := slices.Collect(all_pts.All())
	fmt.Println("remained point count ", len(vs))
	center = side_len / 2
	grid[center][center] = vs[0]
	return
}

func solve_part1(is_test bool) {
	c, g := make_grid(is_test)
	fmt.Println("part1: ", g[c][c])
}

type GCoord struct {
	R, C int
}

func make_grid_coords(grid [][]int) map[int]GCoord {
	res := make(map[int]GCoord, len(grid)*len(grid[0]))
	for y := range grid {
		for x := range grid[0] {
			v := grid[y][x]
			if v == 0 {
				panic("zero value in grid")
			}
			res[v] = GCoord{y, x}
		}
	}
	return res
}

func check_grid_coords(cds map[int]GCoord, bases map[int]GCoord, target int) GCoord {

	g1, g2, g3 := cds[1], cds[2], cds[3]
	g2r := float64(g2.R - g1.R)
	g2c := float64(g2.C - g1.C)
	g3r := float64(g3.R - g1.R)
	g3c := float64(g3.C - g1.C)

	p1, p2, p3 := bases[1], bases[2], bases[3]
	p2r := float64(p2.R - p1.R)
	p2c := float64(p2.C - p1.C)
	p3r := float64(p3.R - p1.R)
	p3c := float64(p3.C - p1.C)

	fmt.Printf("d2 {%f, %f}, d3 {%f, %f}\n", g2r, g2c, g3r, g3c)
	fmt.Printf("p2 {%f, %f}, p3 {%f, %f}\n", p2r, p2c, p3r, p3c)

	dt := g2c*g3r - g2r*g3c
	fmt.Printf("dt : %v\n", dt)

	sx := (p2c*g3r - g2r*p3c) / dt
	sy := (p2r*g3r - g2r*p3r) / dt
	tx := (g2c*p3c - p2c*g3c) / dt
	ty := (g2c*p3r - p2r*g3c) / dt

	get_coord := func(t int) GCoord {
		gt := cds[t]
		fmt.Printf("target cood[%d]: %v\n", t, gt)

		dgx := float64(gt.C - g1.C)
		dgy := float64(gt.R - g1.R)

		ax := float64(p1.C) + dgx*sx + dgy*tx
		ay := float64(p1.R) + dgx*sy + dgy*ty

		return GCoord{R: int(math.Round(ay)), C: int(math.Round(ax))}
	}

	fmt.Printf("1 => %v\n", get_coord(1))
	fmt.Printf("2 => %v\n", get_coord(2))
	fmt.Printf("3 => %v\n", get_coord(3))

	return get_coord(target)
}

func show_grid(grid [][]int) {
	for y := range grid {
		for x := range grid[0] {
			fmt.Printf("%04d ", grid[y][x])
		}
		fmt.Println()
	}
}

func solve_part2(is_test bool) {
	_, grid := make_grid(is_test)
	coords := make_grid_coords(grid)
	part2_bases := map[int]GCoord{
		1: {R: 47, C: 30},
		2: {R: 29, C: 59},
		3: {R: 56, C: 35},
	}

	if is_test {
		part2_bases = map[int]GCoord{
			1: {R: 11, C: 20},
			2: {R: 10, C: 22},
			3: {R: 12, C: 20},
		}
	}

	target := 2026
	if is_test {
		target = 7
	}

	show_grid(grid)

	part2_res := check_grid_coords(coords, part2_bases, target)
	fmt.Println("part2 :", part2_res)
}

// solve day6
func main() {
	solve_part1(false)
	solve_part2(false)
}
